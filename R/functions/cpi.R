# R/functions/cpi.R
# CPI-U acquisition and processing, shared by the Phase 0A spike and the
# BLS-FRED equivalence check. See decisions/2026-12-10_cpi_source_bls.md.
#
# Source: BLS series CUUR0000SA0 (CPI-U, all items, U.S. city average, NSA),
# public domain; cite "U.S. Bureau of Labor Statistics, Consumer Price Index".

BLS_CPI_SERIES <- "CUUR0000SA0"
BLS_CPI_URL    <- "https://download.bls.gov/pub/time.series/cu/cu.data.1.AllItems"

# Download the BLS flat file. BLS may block automated requests that carry no
# owner contact information (bls.gov/bls/blsterms.htm), so a contact address is required; it is read from
# the PGH_BLS_CONTACT environment variable and never written to the repo.
download_bls_cpi <- function(destfile, contact = Sys.getenv("PGH_BLS_CONTACT")) {
  if (!nzchar(contact)) {
    message("CPI download skipped: set PGH_BLS_CONTACT to a contact email (BLS requires an identifying User-Agent).")
    return(invisible(FALSE))
  }
  part <- paste0(destfile, ".part")
  ok <- tryCatch({
    download.file(BLS_CPI_URL, part, mode = "wb", quiet = TRUE, method = "libcurl",
                  headers = c(`User-Agent` = paste0("PGH personal research project (", contact, ")")))
    TRUE
  }, error = function(e) { message("CPI download failed: ", conditionMessage(e)); FALSE })
  # Keep only a file that parses and contains the series (BLS can return an HTML block page).
  if (ok) ok <- tryCatch(nrow(read_bls_cpi(part)) > 0, error = function(e) FALSE)
  if (ok) file.rename(part, destfile) else if (file.exists(part)) unlink(part)
  invisible(ok)
}

# Read monthly values for one series from the BLS flat file.
# Columns: series_id, year, period, value, footnote_codes (tab-separated, padded).
# Annual averages (M13) are dropped. A month BLS did not publish is either
# absent or carries a non-numeric value; both become NA after gridding.
read_bls_cpi <- function(file, series = BLS_CPI_SERIES) {
  raw <- readr::read_tsv(file, col_types = readr::cols(.default = readr::col_character()),
                         trim_ws = TRUE, progress = FALSE)
  names(raw) <- trimws(names(raw))
  stopifnot(all(c("series_id", "year", "period", "value") %in% names(raw)))
  raw |>
    dplyr::filter(series_id == series, grepl("^M(0[1-9]|1[0-2])$", period)) |>
    dplyr::transmute(date = as.Date(sprintf("%s-%s-01", year, substr(period, 2, 3))),
                     cpi  = suppressWarnings(as.numeric(value))) |>
    dplyr::arrange(date)
}

# Read the FRED CSV saved by script 0A-4 (equivalence check only).
read_fred_cpi <- function(file) {
  readr::read_csv(file, show_col_types = FALSE, na = c(".", "", "NA")) |>
    stats::setNames(c("date", "cpi")) |>
    dplyr::arrange(date)
}

# Processing unchanged from script 0A-4. [P09, F05]
# Monthly grid from `start` to the last PUBLISHED month: interior gaps
# interpolated and flagged; nothing extrapolated past the last published value.
# A quarter is usable only with three monthly values.
process_cpi <- function(raw_cpi, start, base_year) {
  raw_cpi <- dplyr::filter(raw_cpi, date >= start)
  last_published <- max(raw_cpi$date[!is.na(raw_cpi$cpi)])
  grid <- tibble::tibble(date = seq(start, last_published, by = "month"))
  monthly <- grid |>
    dplyr::left_join(raw_cpi, by = "date") |>
    dplyr::mutate(imputed = is.na(cpi),
                  cpi = stats::approx(as.numeric(date[!imputed]), cpi[!imputed], as.numeric(date),
                                      rule = 1)$y,
                  year = as.integer(format(date, "%Y")),
                  quarter = (as.integer(format(date, "%m")) - 1) %/% 3 + 1)
  base <- mean(monthly$cpi[monthly$year == base_year])
  q <- monthly |>
    dplyr::group_by(Year = year, Quarter = quarter) |>
    dplyr::summarise(cpi_months = sum(!is.na(cpi)), cpi_q = mean(cpi),
                     cpi_q_has_imputed = any(imputed), .groups = "drop") |>
    dplyr::mutate(cpi_q = dplyr::if_else(cpi_months == 3, cpi_q, NA_real_))
  list(monthly = monthly, base = base, q = q)
}
