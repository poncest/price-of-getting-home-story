# =============================================================================
# PGH · Phase 0A remediation · CPI equivalence check, BLS vs FRED
# Run from the project root:
#   export PGH_BLS_CONTACT="you@example.com"
#   Rscript R/00_phase0a_cpi_equivalence.R
#
# Criteria E1-E5 were registered before this script was run:
# decisions/2026-12-10_cpi_source_bls.md section 3.
#
# Writes only a pass/fail summary (no FRED values are kept):
#   decisions/evidence/2026-12-10_cpi_bls_fred_equivalence.csv
# On PASS: deletes the FRED file(s) in data/raw/cpi/ and relabels the series in
# outputs/phase0/cpi_validation.csv. On FAIL: changes nothing else.
# =============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tibble); library(glue); library(fs)
})
source("R/functions/cpi.R")

CPI_START     <- as.Date("2010-01-01")   # as in R/00_phase0a_spike.R
CPI_BASE_YEAR <- 2024
EXPECTED_GAPS <- as.Date("2025-10-01")
TOL           <- 1e-9
RAW_CPI       <- "data/raw/cpi"
EVIDENCE      <- "decisions/evidence/2026-12-10_cpi_bls_fred_equivalence.csv"

newest <- function(glob) {
  f <- dir_ls(RAW_CPI, glob = glob, fail = FALSE)
  if (length(f)) sort(f, decreasing = TRUE)[1] else NA_character_
}

fred_file <- newest("*CPIAUCNS_*.csv")
if (is.na(fred_file)) stop("No FRED file (CPIAUCNS_*.csv) in ", RAW_CPI, ". Nothing to compare against.")
bls_file <- newest(glue("*{BLS_CPI_SERIES}_*.txt"))
if (is.na(bls_file)) {
  bls_file <- path(RAW_CPI, glue("{BLS_CPI_SERIES}_{Sys.Date()}.txt"))
  if (!download_bls_cpi(bls_file)) stop("BLS download failed; see message above.")
}

fred <- read_fred_cpi(fred_file) |> filter(date >= CPI_START)
bls  <- read_bls_cpi(bls_file)   |> filter(date >= CPI_START)

last_pub    <- function(d) max(d$date[!is.na(d$cpi)])
overlap_end <- min(last_pub(fred), last_pub(bls))
grid <- tibble(date = seq(CPI_START, overlap_end, by = "month")) |>
  left_join(rename(fred, fred = cpi), by = "date") |>
  left_join(rename(bls,  bls  = cpi), by = "date")

fmt <- function(d) if (length(d)) paste(format(d, "%Y-%m"), collapse = "; ") else "none"
res <- list()
add <- function(id, pass, detail) res[[length(res) + 1]] <<- tibble(criterion = id, result = if (pass) "PASS" else "FAIL", detail = detail)

# E1 published values
both <- filter(grid, !is.na(fred), !is.na(bls))
diff_months <- both$date[round(both$fred, 3) != round(both$bls, 3)]
add("E1 published monthly values", length(diff_months) == 0,
    glue("{nrow(both)} months compared ({fmt(CPI_START)} to {fmt(overlap_end)}); differing: {fmt(diff_months)}"))

# E2 source gaps
gap_f <- grid$date[is.na(grid$fred)]; gap_b <- grid$date[is.na(grid$bls)]
add("E2 source gaps", identical(gap_f, gap_b) && identical(gap_f, EXPECTED_GAPS),
    glue("FRED unpublished: {fmt(gap_f)}; BLS unpublished: {fmt(gap_b)}; expected: {fmt(EXPECTED_GAPS)}"))

# E3 imputation (same processing code for both)
pf <- process_cpi(fred, CPI_START, CPI_BASE_YEAR)
pb <- process_cpi(bls,  CPI_START, CPI_BASE_YEAR)
imp <- full_join(filter(pf$monthly, imputed, date <= overlap_end) |> select(date, f = cpi),
                 filter(pb$monthly, imputed, date <= overlap_end) |> select(date, b = cpi), by = "date")
e3 <- nrow(imp) > 0 && !anyNA(imp) && all(abs(imp$f - imp$b) < TOL)
add("E3 imputation", e3,
    glue("imputed months: {fmt(imp$date)}; values FRED {paste(round(imp$f, 4), collapse = '; ')}, BLS {paste(round(imp$b, 4), collapse = '; ')}"))

# E4 quarterly values and base (quarters wholly inside the overlap)
q_end <- function(y, q) as.Date(sprintf("%d-%02d-01", y, q * 3))
qq <- inner_join(select(pf$q, Year, Quarter, f = cpi_q), select(pb$q, Year, Quarter, b = cpi_q),
                 by = c("Year", "Quarter")) |>
  filter(q_end(Year, Quarter) <= overlap_end)
q_bad <- filter(qq, xor(is.na(f), is.na(b)) | (!is.na(f) & abs(f - b) >= TOL))
base_ok <- abs(pf$base - pb$base) < TOL
add("E4 quarterly CPI and 2024 base", nrow(q_bad) == 0 && base_ok,
    glue("{nrow(qq)} quarters compared, {nrow(q_bad)} differ; base FRED {round(pf$base, 3)}, BLS {round(pb$base, 3)}"))

# E5 overall, with retrieval-timing tail reported
tail_f <- fred$date[!is.na(fred$cpi) & fred$date > overlap_end]
tail_b <- bls$date[!is.na(bls$cpi) & bls$date > overlap_end]
all_pass <- all(vapply(res, function(r) r$result == "PASS", logical(1)))
add("E5 no unexplained discrepancies", all_pass,
    glue("months after overlap (timing only, not a failure): FRED {fmt(tail_f)}; BLS {fmt(tail_b)}"))

summary <- bind_rows(res) |>
  mutate(run_at = format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
         fred_file = path_file(fred_file), bls_file = path_file(bls_file))
dir_create(path_dir(EVIDENCE))
write_csv(summary, EVIDENCE)
print(select(summary, criterion, result, detail), n = Inf, width = Inf)

if (all_pass) {
  cv <- "outputs/phase0/cpi_validation.csv"
  if (file_exists(cv)) {
    read_csv(cv, col_types = cols(.default = col_character()), na = character()) |>
      mutate(series = as.character(glue("{BLS_CPI_SERIES} (BLS)"))) |>
      write_csv(cv)
    message("Relabelled series in ", cv, " (values unchanged).")
  }
  fred_all <- dir_ls(RAW_CPI, glob = "*CPIAUCNS_*.csv")
  file_delete(fred_all)
  message("Deleted FRED file(s): ", paste(path_file(fred_all), collapse = ", "))
  message("EQUIVALENCE: PASS. Record the result in decisions/2026-12-10_cpi_source_bls.md section 6.")
} else {
  message("EQUIVALENCE: FAIL. Nothing changed. Record the discrepancy; keep the FRED file only until the investigation closes.")
  quit(status = 1)
}
