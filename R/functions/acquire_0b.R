# =============================================================================
# PGH · Phase 0B acquisition functions (S4, and DB1C cache for S3 files)
# -----------------------------------------------------------------------------
# Used by R/02_phase0b_acquire.R. Built on R/functions/provenance.R.
#
# Rules carried from the approved records:
#   - Every source file is registered (acquisition register) before use;
#     manual files must match their register row (chain of custody).
#   - DB1B cache format is unchanged from Phase 0A (PROCESSING_VERSION "0A-2"),
#     so the five 0A caches stay valid under the same cache rule.
#   - DB1C cache: full-file validation FIRST (schema, one reporting month,
#     MktID unique, MktID year-month prefix = RpYear/RpMonth, raw V_Yield counts),
#     then GEOGRAPHIC filtering only. No V_Yield screen, no fare floor. Both
#     reporting and scheduled-travel period fields kept. Zips kept.
#   - A failed period is logged and reported; it is never skipped silently.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(glue) })

DB1B_PROCESSING_VERSION <- "0A-2"   # unchanged cache format (0A rule)
DB1C_PROCESSING_VERSION <- "0B-1"
PR_STATE <- "PR"

DB1B_PROV_FILE <- "data/interim/_provenance.csv"           # shared with 0A
DB1C_PROV_FILE <- "data/interim/_provenance_db1c.csv"
ACQ_LOG_FILE   <- "outputs/phase0b/acquisition_log.csv"

# Cache I/O (tests may override these two).
write_cache <- function(x, p) arrow::write_parquet(x, p)
read_cache  <- function(p) arrow::read_parquet(p)

zip_ok <- function(z) isTRUE(tryCatch(nrow(utils::unzip(z, list = TRUE)) >= 1,
                                      error = function(e) FALSE, warning = function(w) FALSE))

acq_log <- function(source, period, status, detail = "", log_file = ACQ_LOG_FILE) {
  row <- tibble(logged_at = prov_stamp(Sys.time()), source, period = as.character(period),
                status, detail = as.character(detail))
  dir_create(path_dir(log_file))
  write_csv(row, log_file, append = file_exists(log_file), na = "")
  message(sprintf("%-5s %-7s %s %s", source, period, status, if (nzchar(detail)) paste0("(", detail, ")") else ""))
  invisible(row)
}

read_prov <- function(f) {
  if (!file_exists(f)) return(tibble())
  read_csv(f, col_types = cols(.default = "c"), na = character(), show_col_types = FALSE)
}
upsert_prov <- function(f, rec, src, per) {
  prov <- read_prov(f)
  if (nrow(prov)) prov <- prov[!(prov$source == src & prov$period == per), , drop = FALSE]
  out <- bind_rows(prov, rec |> mutate(across(everything(), as.character)))
  out[is.na(out)] <- ""
  write_csv(out, f, na = "")
}

# ---- DB1B ------------------------------------------------------------------
DB1B_REQ <- c("MktID", "Year", "Quarter", "Origin", "Dest", "OriginState", "DestState",
              "OriginAirportID", "DestAirportID", "Passengers", "BulkFare", "MktCoupons")
DB1B_FARE_ALIASES <- c("MktFare", "MarketFare")
DB1B_OPT <- c("MktMilesFlown", "NonStopMiles", "RPCarrier", "ItinGeoType", "MktGeoType")

db1b_url <- function(y, q) glue(
  "https://transtats.bts.gov/PREZIP/Origin_and_Destination_Survey_DB1BMarket_{y}_{q}.zip")

db1b_cache_valid <- function(parquet, prov_row, y, q) {
  if (!file_exists(parquet) || nrow(prov_row) != 1) return("no cache")
  if (prov_row$processing_version != DB1B_PROCESSING_VERSION) return("processing version changed")
  if (prov_md5(parquet) != prov_row$cache_md5) return("cache checksum mismatch")
  d <- tryCatch(read_cache(parquet), error = function(e) NULL)
  if (is.null(d)) return("cache unreadable")
  if (!all(c(DB1B_REQ, "MktFare") %in% names(d))) return("cache schema invalid")
  if (nrow(d) > 0 && !all(d$Year == y & d$Quarter == q)) return("cache period mismatch")
  "valid"
}

acquire_db1b_period <- function(y, q, fetch = utils::download.file, wait = 5, attempts = 3,
                                keep_zip = FALSE) {
  period  <- sprintf("%dQ%d", y, q)
  parquet <- path("data/interim", glue("db1b_pr_{y}_Q{q}.parquet"))
  prov    <- read_prov(DB1B_PROV_FILE)
  prow    <- if (nrow(prov)) prov[prov$source == "DB1B" & prov$period == period, , drop = FALSE] else prov
  cs <- db1b_cache_valid(parquet, prow, y, q)
  if (cs == "valid") { acq_log("DB1B", period, "cached, validated"); return(TRUE) }
  if (cs != "no cache") { acq_log("DB1B", period, "WARN cache rejected", cs); file_delete(parquet) }

  zip <- path("data/raw/db1b", glue("DB1BMarket_{y}_Q{q}.zip"))
  dir_create(path_dir(zip))
  a <- acquire_by_script(db1b_url(y, q), zip, "DB1B", period, validate = zip_ok,
                         attempts = attempts, fetch = fetch, wait = wait)
  if (!a$ok) { acq_log("DB1B", period, "FAILED acquisition", a$action); return(FALSE) }

  hdr <- names(read_csv(zip, n_max = 0, show_col_types = FALSE))
  fare_col <- intersect(DB1B_FARE_ALIASES, hdr)
  miss <- setdiff(DB1B_REQ, hdr)
  if (length(miss) || !length(fare_col)) {
    acq_log("DB1B", period, "FAILED schema",
            paste(c(miss, if (!length(fare_col)) "MktFare/MarketFare"), collapse = "; "))
    return(FALSE)
  }
  d <- read_csv(zip, col_select = any_of(c(DB1B_REQ, fare_col[1], DB1B_OPT)),
                show_col_types = FALSE, progress = FALSE)
  rows_total <- nrow(d)
  if (!all(d$Year == y & d$Quarter == q)) {
    acq_log("DB1B", period, "FAILED period mismatch", "rows outside the manifest quarter")
    return(FALSE)
  }
  d <- d |> rename(MktFare = all_of(fare_col[1])) |>
    filter(OriginState == PR_STATE | DestState == PR_STATE)
  write_cache(d, parquet)
  rec <- tibble(source = "DB1B", period, url = as.character(db1b_url(y, q)), local_file = parquet,
                bytes = a$row$bytes, md5 = a$row$md5, retrieved_at = a$row$retrieved_at,
                rows_total = rows_total, rows_pr = nrow(d), cache_md5 = prov_md5(parquet),
                processing_version = DB1B_PROCESSING_VERSION,
                register_id = a$row$register_id, retrieved_at_basis = a$row$retrieved_at_basis,
                fare_col = fare_col[1])
  upsert_prov(DB1B_PROV_FILE, rec, "DB1B", period)
  if (!keep_zip) file_delete(zip)   # register row keeps size, checksum and time
  acq_log("DB1B", period, "acquired", glue("{rows_total} rows; {nrow(d)} PR rows; fare column {fare_col[1]}"))
  TRUE
}

# ---- CPI (B0) --------------------------------------------------------------
bls_fetch <- function(contact) function(url, destfile, ...) {
  utils::download.file(url, destfile, mode = "wb", quiet = TRUE, method = "libcurl",
                       headers = c(`User-Agent` = paste0("PGH personal research project (", contact, ")")))
}
acquire_cpi <- function(contact = Sys.getenv("PGH_BLS_CONTACT"), fetch = NULL, date = Sys.Date()) {
  if (is.null(fetch)) {
    if (!nzchar(contact)) { acq_log("CPI", "2010-01+", "FAILED", "set PGH_BLS_CONTACT"); return(FALSE) }
    fetch <- bls_fetch(contact)
  }
  dest <- path("data/raw/cpi", glue("{BLS_CPI_SERIES}_{date}.txt"))
  dir_create(path_dir(dest))
  ok_cpi <- function(p) isTRUE(tryCatch(nrow(read_bls_cpi(p)) > 0, error = function(e) FALSE))
  a <- acquire_by_script(BLS_CPI_URL, dest, "CPI", "2010-01+", validate = ok_cpi,
                         attempts = 1, fetch = fetch, wait = 0)   # one request per run (BLS terms)
  if (!a$ok) { acq_log("CPI", "2010-01+", "FAILED acquisition", a$action); return(FALSE) }
  acq_log("CPI", "2010-01+", if (startsWith(a$action, "reused")) "reused (registered)" else "acquired",
          path_file(dest))
  TRUE
}

# ---- DB1C cache (registered manual zips) -------------------------------------
DB1C_REQ <- c("MktID", "RpYear", "RpQuarter", "RpMonth", "SchFlYear", "SchFlQuarter", "SchFlMonth",
              "Origin", "Dest", "OriginState", "DestState", "OriginAirportID", "DestAirportID",
              "Passengers", "MktAmount", "V_Yield", "MktCoupons")
DB1C_DOC_ALIASES <- c(MKTID = "MktID", SchFlYr = "SchFlYear", SchFlMo = "SchFlMonth", VYield = "V_Yield")
DB1C_TYPES <- list(MktID = "c", RpYear = "i", RpQuarter = "i", RpMonth = "i", SchFlYear = "i",
                   SchFlQuarter = "i", SchFlMonth = "i", Origin = "c", Dest = "c",
                   OriginState = "c", DestState = "c", OriginAirportID = "c", DestAirportID = "c",
                   Passengers = "d", MktAmount = "d", V_Yield = "c", MktCoupons = "d",
                   NonStopMiles = "d", MilesTraveled = "d", PurchaseWindowGroup = "c",
                   Break_LegacyLogic = "c", MktGeoType = "c", ItinGeoType = "c",
                   RpCarrier = "c", IssuingCarrier = "c")

db1c_month_from_name <- function(z) as.integer(sub("^DB1C\\.MARKET\\.([0-9]{6})\\..*$", "\\1", path_file(z)))

cache_db1c_file <- function(z, chunk_size = 1e6) {
  ym <- db1c_month_from_name(z)
  period <- as.character(ym)
  parquet <- path("data/interim", glue("db1c_pr_{ym}.parquet"))

  v <- verify_registered(z)                                   # chain of custody
  if (!v$ok) { acq_log("DB1C", period, "FAILED custody", v$status); return(FALSE) }

  prov <- read_prov(DB1C_PROV_FILE)
  prow <- if (nrow(prov)) prov[prov$source == "DB1C" & prov$period == period, , drop = FALSE] else prov
  if (file_exists(parquet) && nrow(prow) == 1 && prow$processing_version == DB1C_PROCESSING_VERSION &&
      prow$raw_md5 == v$row$md5 && prow$cache_md5 == prov_md5(parquet)) {
    acq_log("DB1C", period, "cached, validated"); return(TRUE)
  }
  if (file_exists(parquet)) { acq_log("DB1C", period, "WARN cache rejected", "rebuilding"); file_delete(parquet) }

  hdr_raw <- names(read_csv(z, n_max = 0, show_col_types = FALSE))
  hdr <- ifelse(hdr_raw %in% names(DB1C_DOC_ALIASES), DB1C_DOC_ALIASES[hdr_raw], hdr_raw)
  miss <- setdiff(DB1C_REQ, hdr)
  if (length(miss)) { acq_log("DB1C", period, "FAILED schema", paste(miss, collapse = "; ")); return(FALSE) }
  keep <- intersect(names(DB1C_TYPES), hdr)
  orig <- hdr_raw[match(keep, hdr)]
  collector <- function(t) switch(t, c = col_character(), i = col_integer(), d = col_double())
  types <- do.call(cols_only, setNames(lapply(DB1C_TYPES[keep], collector), orig))

  # Full-file validation while streaming; keep PR rows only (geographic filter only).
  st <- new.env()
  st$rows <- 0; st$months <- integer(); st$prefix_bad <- 0; st$ids <- list()
  st$vy <- integer(0)
  cb <- DataFrameCallback$new(function(x, pos) {
    names(x) <- keep[match(names(x), orig)]
    st$rows <- st$rows + nrow(x)
    st$months <- union(st$months, unique(x$RpYear * 100L + x$RpMonth))
    st$prefix_bad <- st$prefix_bad + sum(substr(x$MktID, 1, 6) != sprintf("%04d%02d", x$RpYear, x$RpMonth),
                                         na.rm = TRUE) + sum(is.na(x$MktID))
    st$ids[[length(st$ids) + 1]] <- x$MktID
    vy <- table(ifelse(is.na(x$V_Yield), "<blank>", x$V_Yield))
    for (k in names(vy)) st$vy[k] <- (if (is.na(st$vy[k])) 0L else st$vy[k]) + as.integer(vy[[k]])
    filter(x, OriginState == PR_STATE | DestState == PR_STATE)
  })
  d <- read_csv_chunked(z, cb, chunk_size = chunk_size, col_types = types,
                        na = c("", "NA", "Null"), progress = FALSE)
  n_dup <- sum(duplicated(unlist(st$ids, use.names = FALSE))); st$ids <- NULL; gc(verbose = FALSE)

  checks <- c(
    one_reporting_month   = length(st$months) == 1 && st$months == ym,
    mktid_unique          = n_dup == 0,
    mktid_prefix_matches  = st$prefix_bad == 0)
  vy_txt <- paste(sprintf("%s=%d", names(st$vy), st$vy), collapse = "; ")
  if (!all(checks)) {
    acq_log("DB1C", period, "FAILED source validation",
            glue("{paste(names(checks)[!checks], collapse = ', ')}; months={paste(st$months, collapse = ',')}; ",
                 "duplicate MktID={n_dup}; prefix mismatches={st$prefix_bad}"))
    return(FALSE)
  }
  d <- mutate(d, .src_file = path_file(z))
  write_cache(d, parquet)
  rec <- tibble(source = "DB1C", period, raw_file = as.character(z), raw_md5 = v$row$md5,
                register_id = v$row$register_id, rows_total = st$rows, rows_pr = nrow(d),
                reporting_months = paste(st$months, collapse = ","), mktid_duplicates = n_dup,
                mktid_prefix_mismatches = st$prefix_bad, v_yield_raw_counts = vy_txt,
                cache_file = parquet, cache_md5 = prov_md5(parquet),
                processing_version = DB1C_PROCESSING_VERSION, cached_at = prov_stamp(Sys.time()))
  upsert_prov(DB1C_PROV_FILE, rec, "DB1C", period)
  acq_log("DB1C", period, "cached", glue("{st$rows} rows validated; {nrow(d)} PR rows; V_Yield {vy_txt}"))
  TRUE
}
