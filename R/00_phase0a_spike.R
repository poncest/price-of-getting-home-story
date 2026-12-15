# =============================================================================
# PGH · Phase 0A — Feasibility spike
# -----------------------------------------------------------------------------
# Gate question: Is full data acquisition justified?
#
# This script issues a TECHNICAL FEASIBILITY VERDICT only. It does not authorize
# the project: separate project authorization checks must close first
# (_STATUS.md, _PLAN.md §6).
#
# Scope rule (_PLAN.md §2): origin in the 50 states + DC; destination any PR
# airport; scheduled PASSENGER service only (T-100 class F, seats > 0). Cargo
# (class G), charters (L, P) and private aviation are excluded. The set of PR
# airports is DISCOVERED from T-100, not hardcoded.
#
# Run from the project root (the folder holding price-of-getting-home.Rproj).
# Thresholds were predeclared in _PLAN.md §7 before any results were seen.
# Change them only through a dated record in decisions/.
#
# Requirements traced as [P01]..[P14]; review fixes traced as [F01]..[F07].
# Failure-path tests: tests/phase0a/run_failure_tests.R
#
# OUTPUT CONTRACT (outputs/phase0/)
#   acquisition_manifest.csv       planned vs acquired, checksums            [P07, P11]
#   schema_validation.csv          required/optional columns per file         [P13, F03]
#   airport_discovery.csv          PR airports by service class and year      [P01]
#   fare_coverage.csv              EXPECTED airport-quarter grid with status  [P03, P05, P09, F01]
#   route_coverage.csv             sampled pax per origin -> PR route         [P03]
#   fare_exclusions.csv            every screen, records and passengers       [P04, P14, F04]
#   fare_distribution.csv          exact weighted quantiles and tails         [P05]
#   access_coverage.csv            monthly T-100 service, missing vs zero     [P06, F05]
#   missing_periods.csv            every source period not available          [P06, F05]
#   integrity_checks.csv           duplicates, period matches, completeness   [F02, F05]
#   series_break_diagnostics.csv   matched Q2->Q3 steps across the break      [P08]
#   reporting_vs_travel_period.csv DB1C reporting vs scheduled travel qtr     [P08]
#   db1c_validity_sensitivity.csv  DB1C under documented / provisional / floor-only rules
#   source_reconciliation.csv      survey vs T-100 inbound passengers         [P10]
#   cpi_validation.csv             CPI months, imputations, quarter usability [P09, F05]
#   gate_assessment.md             technical feasibility verdict + evidence   [P10, P12, F06, F07]
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(purrr)
  library(tidyr)
  library(stringr)
  library(tibble)
  library(arrow)
  library(glue)
  library(fs)
})

source("R/functions/cpi.R")   # CPI helpers (0A-5)
t_start <- Sys.time()

# ---- 0. Configuration (predeclared) ------------------------------------------
PHASE              <- "0A"
SCRIPT_VERSION     <- "0A-5"     # 0A-5: CPI acquired directly from BLS (was FRED). 0A-4: robust DB1B download
                                 # 0A-3: real DB1C column names, chunked DB1C read, provisional V_Yield screen
PROCESSING_VERSION <- "0A-2"     # DB1B cache format version; bump when cache-producing code changes [F03]
RAW     <- "data/raw"
INTERIM <- "data/interim"
OUT     <- "outputs/phase0"
dir_create(c(path(RAW, c("db1b", "db1c", "t100", "cpi")), INTERIM, OUT))

MAINLAND  <- c(state.abb, "DC")   # 50 states + DC
PR_STATE  <- "PR"
PAX_CLASS <- "F"                  # T-100 scheduled passenger/cargo service
EXCLUDED_CLASSES <- c(G = "scheduled all-cargo", L = "non-scheduled passenger charter",
                      P = "non-scheduled all-cargo charter")

THRESH <- list(
  min_pax_quarter = 100,   # sampled inbound pax per airport-quarter (screening, not precision)
  min_pax_year    = 400,   # annual fallback (evaluated in 0B)
  min_fare        = 25,    # USD nominal; sensitivity-tested in 0B
  partial_month   = 0.5    # a T-100 month with < 50% of its year's median row count = partial
)
CPI_BASE_YEAR <- 2024
SAMPLE_RATE   <- c(DB1B = 0.10, DB1C = 0.40)

# DB1C fare validity (decisions/2026-12-10_db1c_v_yield.md). UNRESOLVED.
# Documented rule (BTS record description, field 47): V_Yield 1 = valid, 0 = invalid.
# Real files (Jul–Sep 2025): ~99% of rows are "0", ~1% blank ($0 fares), none "1".
# The documented rule is preserved below and reported as a sensitivity, but would
# drop every DB1C fare. Phase 0A runs on a clearly labeled PROVISIONAL screen.
DB1C_VALIDITY_RULES <- c(
  documented_v1  = "V_Yield == \"1\"  (BTS record description; preserved)",
  provisional_v0 = "V_Yield == \"0\"  (provisional: blanks excluded; pending BTS clarification)",
  floor_only     = "V_Yield ignored  (sensitivity: fare floor only)")
DB1C_VALIDITY_RULE <- "provisional_v0"
KEEP_ZIPS     <- FALSE
DOWNLOAD_ATTEMPTS <- 3
options(timeout = max(3600, getOption("timeout")))   # DB1B zips are 75–110 MB; R's default is 60 s

# Phase 0A acquisition manifest [P07, P08]
SPIKE_DB1B <- tribble(~year, ~quarter,
  2010, 1,   # earliest schema
  2019, 4,   # pre-pandemic Q4
  2024, 2,   # matched-season pair, part 1
  2024, 3,   # matched-season pair, part 2
  2025, 2)   # last legacy quarter
SPIKE_DB1C_MONTHS <- tibble(year = 2025, month = 7:9)   # first DB1C quarter
SPIKE_T100_YEARS  <- c(2010, 2019, 2024, 2025, 2026)
# Latest T-100 month expected to be released. CHECK the TranStats release page
# (transtats.bts.gov/releaseinfo.asp) before running and set it here. [F05]
T100_EXPECTED_LATEST <- "2026-09"
CPI_START <- as.Date("2010-01-01")

# Names for display only. Never used to filter: eligibility comes from data. [P01]
PR_AIRPORT_REF <- tribble(~airport, ~airport_name,
  "SJU", "Luis Muñoz Marín International (San Juan/Carolina)",
  "BQN", "Rafael Hernández International (Aguadilla)",
  "PSE", "Mercedita International (Ponce)",
  "SIG", "Fernando Luis Ribas Dominicci / Isla Grande (San Juan)",
  "NRR", "José Aponte de la Torre (Ceiba)",
  "RVR", "José Aponte de la Torre (Ceiba), alternate code",
  "VQS", "Antonio Rivera Rodríguez (Vieques)",
  "CPX", "Benjamín Rivera Noriega (Culebra)",
  "MAZ", "Eugenio María de Hostos (Mayagüez)",
  "ARE", "Antonio (Nery) Juarbe Pol (Arecibo)",
  "HUC", "Dr. Hermenegildo Ortiz Quiñones (Humacao)",
  "FAJ", "Diego Jiménez Torres (Fajardo)")

# ---- Stale-report invalidation [F07] -------------------------------------------
# Remove every previous output, then write a placeholder verdict. If this run
# stops early, the placeholder (or a failure verdict) is what remains.
file_delete(dir_ls(OUT, type = "file"))
GATE_FILE <- path(OUT, "gate_assessment.md")
writeLines(c("# PGH · Phase 0A gate assessment", "",
             glue("## Technical feasibility verdict: INCOMPLETE"), "",
             glue("Run started {format(t_start, '%Y-%m-%d %H:%M %Z')} and did not finish."),
             "Any earlier result is invalidated."), GATE_FILE)

fail_run <- function(msg) {
  writeLines(c("# PGH · Phase 0A gate assessment", "",
               "## Technical feasibility verdict: NOT READY (run stopped)", "",
               glue("Run started {format(t_start, '%Y-%m-%d %H:%M %Z')}."), "",
               glue("**Stop reason:** {msg}"), "",
               "Fix the cause and re-run. No other gate was evaluated."), GATE_FILE)
  stop(msg, call. = FALSE)
}

# ---- Helpers -------------------------------------------------------------------
md5 <- function(p) unname(tools::md5sum(p))

# A zip is usable only if its central directory opens and lists at least one file.
zip_ok <- function(z) file_exists(z) && isTRUE(tryCatch(nrow(utils::unzip(z, list = TRUE)) >= 1,
                                                        error = function(e) FALSE,
                                                        warning = function(w) FALSE))

# Download to <dest>.part; keep it only if the transfer finished without warnings
# AND the result opens as a zip. Retries with a short wait. Returns TRUE/FALSE.
safe_download <- function(url, dest, attempts = DOWNLOAD_ATTEMPTS) {
  part <- paste0(dest, ".part")
  for (i in seq_len(attempts)) {
    if (file_exists(part)) file_delete(part)
    ok <- tryCatch({ download.file(url, part, mode = "wb", quiet = TRUE); TRUE },
                   warning = function(w) { message("  attempt ", i, ": ", conditionMessage(w)); FALSE },
                   error   = function(e) { message("  attempt ", i, ": ", conditionMessage(e)); FALSE })
    if (ok && zip_ok(part)) { file_move(part, dest); return(TRUE) }
    if (file_exists(part)) file_delete(part)
    if (i < attempts) Sys.sleep(5 * i)
  }
  FALSE
}
bytes_of <- function(p) as.character(as.numeric(file_size(p)))
stamp <- function(t) format(t, "%Y-%m-%d %H:%M:%S %Z")

# Exact passenger-weighted quantile (inverse of the weighted CDF). [P05]
wquantile <- function(x, w, probs) {
  keep <- !is.na(x) & !is.na(w) & w > 0
  x <- x[keep]; w <- w[keep]
  if (length(x) == 0) return(rep(NA_real_, length(probs)))
  o  <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w)
  vapply(probs, \(p) x[which(cw >= p - 1e-12)[1]], numeric(1))
}

schema_log <- list()
check_schema <- function(source, file, cols_found, required, optional = character(),
                         context = "source file") {                     # [P13]
  miss_req <- setdiff(required, cols_found)
  miss_opt <- setdiff(optional, cols_found)
  schema_log[[length(schema_log) + 1]] <<- tibble(
    source, file = path_file(file), context, n_columns = length(cols_found),
    required_missing = paste(miss_req, collapse = "; "),
    optional_missing = paste(miss_opt, collapse = "; "),
    status = if (length(miss_req) == 0) "PASS" else "FAIL")
  length(miss_req) == 0
}

manifest_log <- list()
log_manifest <- function(...) manifest_log[[length(manifest_log) + 1]] <<-
  tibble(...) |> mutate(across(everything(), as.character))

integrity_log <- list()
log_ok <- function(check, source, ok, detail = "") {
  integrity_log[[length(integrity_log) + 1]] <<- tibble(
    check, source, value = as.character(ok), blocking = !ok,
    status = if (ok) "PASS" else "FAIL", detail)
}

prov_file <- path(INTERIM, "_provenance.csv")
provenance <- if (file_exists(prov_file)) {
  read_csv(prov_file, show_col_types = FALSE, col_types = cols(.default = "c"))
} else tibble(source = character(), period = character(), url = character(),
              local_file = character(), bytes = character(), md5 = character(),
              retrieved_at = character(), rows_total = character(), rows_pr = character(),
              cache_md5 = character(), processing_version = character())

# ---- 1. DB1B Market (automatic) ----------------------------------------------
DB1B_REQ <- c("MktID", "Year", "Quarter", "Origin", "Dest", "OriginState", "DestState",
              "OriginAirportID", "DestAirportID", "Passengers", "BulkFare", "MktCoupons")
DB1B_FARE_ALIASES <- c("MktFare", "MarketFare")
DB1B_OPT <- c("MktMilesFlown", "NonStopMiles", "RPCarrier", "ItinGeoType", "MktGeoType")
DB1B_CACHE_REQ <- c(DB1B_REQ, "MktFare")

db1b_url <- function(y, q) glue(
  "https://transtats.bts.gov/PREZIP/Origin_and_Destination_Survey_DB1BMarket_{y}_{q}.zip")

# A cached parquet is reused only if schema, period, checksum and version all hold. [F03]
validate_cache <- function(parquet, prov, y, q) {
  if (!file_exists(parquet) || nrow(prov) != 1) return("no cache")
  if (is.na(prov$processing_version) || prov$processing_version != PROCESSING_VERSION)
    return("processing version changed")
  if (is.na(prov$cache_md5) || md5(parquet) != prov$cache_md5) return("cache checksum mismatch")
  d <- tryCatch(read_parquet(parquet), error = function(e) NULL)
  if (is.null(d)) return("cache unreadable")
  if (!check_schema("DB1B", parquet, names(d), DB1B_CACHE_REQ, context = "cache"))
    return("cache schema invalid")
  if (nrow(d) > 0 && !all(d$Year == y & d$Quarter == q)) return("cache period mismatch")
  "valid"
}

acquire_db1b <- function(y, q) {
  period  <- sprintf("%dQ%d", y, q)
  parquet <- path(INTERIM, glue("db1b_pr_{y}_Q{q}.parquet"))
  prov    <- filter(provenance, source == "DB1B", period == !!period)

  cache_status <- validate_cache(parquet, prov, y, q)
  if (cache_status == "valid") {
    log_manifest(source = "DB1B", period, url = prov$url, local_file = parquet,
                 status = "acquired (cached, validated)", bytes = prov$bytes, md5 = prov$md5,
                 retrieved_at = prov$retrieved_at, rows_total = prov$rows_total,
                 rows_pr = prov$rows_pr)
    return(parquet)
  }
  if (cache_status != "no cache") {
    message(glue("DB1B {period}: cache rejected ({cache_status}); re-acquiring."))
    integrity_log[[length(integrity_log) + 1]] <<- tibble(
      check = glue("DB1B {period} cache rejected"), source = "DB1B", value = cache_status,
      blocking = FALSE, status = "WARN",
      detail = "Re-acquisition attempted; G1 fails if it did not succeed")
    file_delete(parquet)
  }

  url <- db1b_url(y, q)
  zip <- path(RAW, "db1b", glue("DB1BMarket_{y}_Q{q}.zip"))
  # A zip left by an interrupted download is removed and fetched again.
  if (file_exists(zip) && !zip_ok(zip)) {
    message(glue("DB1B {period}: existing zip is incomplete or corrupt ({file_size(zip)}); removing."))
    integrity_log[[length(integrity_log) + 1]] <<- tibble(
      check = glue("DB1B {period} incomplete zip removed"), source = "DB1B",
      value = as.character(as.numeric(file_size(zip))), blocking = FALSE, status = "WARN",
      detail = "Re-download attempted; G1 fails if it did not succeed")
    file_delete(zip)
  }
  if (!file_exists(zip)) {
    message(glue("Downloading DB1B Market {period} ..."))
    ok <- safe_download(url, zip)
    if (!ok) {
      status <- if (cache_status == "no cache")
        glue("FAILED download ({DOWNLOAD_ATTEMPTS} attempts; incomplete or not a valid zip)") else
        glue("FAILED: cache rejected ({cache_status}) and re-download failed")
      log_manifest(source = "DB1B", period, url, local_file = zip, status,
                   bytes = NA, md5 = NA, retrieved_at = NA, rows_total = NA, rows_pr = NA)
      return(NULL)
    }
  }
  retrieved_at <- stamp(Sys.time())
  bytes <- bytes_of(zip); hash <- md5(zip)

  hdr <- names(read_csv(zip, n_max = 0, show_col_types = FALSE))
  fare_col <- intersect(DB1B_FARE_ALIASES, hdr)
  if (!check_schema("DB1B", zip, hdr,
                    c(DB1B_REQ, if (length(fare_col)) fare_col[1] else "MktFare"), DB1B_OPT)) {
    log_manifest(source = "DB1B", period, url, local_file = zip, status = "FAILED schema",
                 bytes, md5 = hash, retrieved_at, rows_total = NA, rows_pr = NA)
    return(NULL)
  }

  d <- read_csv(zip, col_select = any_of(c(DB1B_REQ, fare_col[1], DB1B_OPT)),
                show_col_types = FALSE, progress = FALSE)
  rows_total <- nrow(d)
  # Every row must belong to the manifest period. [F05]
  period_ok <- all(d$Year == y & d$Quarter == q)
  log_ok(glue("DB1B rows match manifest period"), "DB1B", period_ok, period)
  if (!period_ok) {
    log_manifest(source = "DB1B", period, url, local_file = zip,
                 status = "FAILED period mismatch", bytes, md5 = hash, retrieved_at,
                 rows_total, rows_pr = NA)
    return(NULL)
  }
  d <- d |>
    rename(MktFare = all_of(fare_col[1])) |>
    filter(OriginState == PR_STATE | DestState == PR_STATE)
  write_parquet(d, parquet)
  if (!KEEP_ZIPS) file_delete(zip)

  rec <- tibble(source = "DB1B", period, url = as.character(url), local_file = parquet,
                bytes, md5 = hash, retrieved_at, rows_total = as.character(rows_total),
                rows_pr = as.character(nrow(d)), cache_md5 = md5(parquet),
                processing_version = PROCESSING_VERSION)
  provenance <<- bind_rows(filter(provenance, !(source == "DB1B" & period == !!period)), rec)
  write_csv(provenance, prov_file)
  log_manifest(rec |> select(-cache_md5, -processing_version) |>
                 mutate(status = "acquired", .after = local_file))
  parquet
}

db1b_files <- map2(SPIKE_DB1B$year, SPIKE_DB1B$quarter, acquire_db1b) |> compact() |> unlist()

# Read ONLY the manifest's parquet files, never the whole cache folder. [P07]
db1b <- map_dfr(db1b_files, read_parquet)

# ---- 2. DB1C Market (manual download) ----------------------------------------
# Names as they appear in the real files (Jul–Sep 2025 downloads). The BTS record
# description spells four of them differently; those spellings are accepted too.
DB1C_REQ <- c("MktID", "RpYear", "RpQuarter", "RpMonth", "SchFlYear", "SchFlQuarter", "SchFlMonth",
              "Origin", "Dest", "OriginState", "DestState", "OriginAirportID", "DestAirportID",
              "Passengers", "MktAmount", "V_Yield", "MktCoupons")
DB1C_DOC_ALIASES <- c(MKTID = "MktID", SchFlYr = "SchFlYear", SchFlMo = "SchFlMonth", VYield = "V_Yield")
DB1C_OPT <- c("NonStopMiles", "MilesTraveled", "PurchaseWindowGroup", "Break_LegacyLogic",
              "MktGeoType", "ItinGeoType", "RpCarrier", "IssuingCarrier")

db1c_zips <- dir_ls(path(RAW, "db1c"), regexp = "\\.zip$", fail = FALSE)
target_ym <- with(SPIKE_DB1C_MONTHS, year * 100 + month)
db1c_month_files <- tibble(ym = numeric(), file = character(), file_md5 = character())

DB1C_TYPES <- list(MktID = "c", RpYear = "i", RpQuarter = "i", RpMonth = "i", SchFlYear = "i",
                   SchFlQuarter = "i", SchFlMonth = "i", Origin = "c", Dest = "c",
                   OriginState = "c", DestState = "c", OriginAirportID = "c", DestAirportID = "c",
                   Passengers = "d", MktAmount = "d", V_Yield = "c", MktCoupons = "d",
                   NonStopMiles = "d", MilesTraveled = "d", PurchaseWindowGroup = "c",
                   Break_LegacyLogic = "c", MktGeoType = "c", ItinGeoType = "c",
                   RpCarrier = "c", IssuingCarrier = "c")

read_db1c <- function(z) {
  hdr_raw <- names(read_csv(z, n_max = 0, show_col_types = FALSE))
  # Map documented spellings onto the real ones so either file vintage works.
  hdr <- ifelse(hdr_raw %in% names(DB1C_DOC_ALIASES), DB1C_DOC_ALIASES[hdr_raw], hdr_raw)
  if (!check_schema("DB1C", z, hdr, DB1C_REQ, DB1C_OPT)) return(NULL)
  keep <- intersect(names(DB1C_TYPES), hdr)
  # Real monthly files unzip to 5–6.5 GB: stream in chunks, keep only PR rows.
  # V_Yield is read as TEXT so its raw coding is preserved. [P07, F05]
  orig_names <- hdr_raw[match(keep, hdr)]
  collector  <- function(t) switch(t, c = col_character(), i = col_integer(), d = col_double())
  types <- do.call(cols_only, setNames(lapply(DB1C_TYPES[keep], collector), orig_names))
  seen <- new.env(); seen$months <- integer(); seen$rows <- 0
  cb <- DataFrameCallback$new(function(x, pos) {
    names(x) <- keep[match(names(x), orig_names)]
    seen$rows   <- seen$rows + nrow(x)
    seen$months <- union(seen$months, unique(x$RpYear * 100L + x$RpMonth))
    filter(x, (RpYear * 100 + RpMonth) %in% target_ym,
           OriginState == PR_STATE | DestState == PR_STATE)
  })
  d <- read_csv_chunked(z, cb, chunk_size = 1e6, col_types = types,
                        na = c("", "NA", "Null"), progress = FALSE)
  rows_total <- seen$rows
  hash <- md5(z)
  months_in_file <- sort(seen$months)
  db1c_month_files <<- bind_rows(db1c_month_files,
    tibble(ym = months_in_file, file = path_file(z), file_md5 = hash))
  d <- mutate(d, .src_file = path_file(z))
  months <- sort(unique(d$RpYear * 100 + d$RpMonth))
  log_manifest(source = "DB1C",
               period = if (length(months)) paste(months, collapse = ",") else "none in manifest",
               url = "manual: bts.gov O&D Market (DB1C)", local_file = as.character(z),
               status = if (length(months)) "acquired" else "ignored (no manifest months)",
               bytes = bytes_of(z), md5 = hash,
               retrieved_at = stamp(file_info(z)$modification_time),
               rows_total = rows_total, rows_pr = nrow(d))
  d
}
db1c <- map_dfr(db1c_zips, read_db1c)

# Each manifest month exactly once, from exactly one file. [F02, F05]
month_supply <- db1c_month_files |>
  filter(ym %in% target_ym) |>
  group_by(ym) |>
  summarise(n_files = n_distinct(file), files = paste(file, collapse = "; "), .groups = "drop")
for (ym in target_ym) {
  n <- month_supply$n_files[month_supply$ym == ym]
  n <- if (length(n)) n else 0L
  log_ok(glue("DB1C month {ym} supplied by exactly one file"), "DB1C", n == 1,
         if (n == 0) "missing" else month_supply$files[month_supply$ym == ym])
  if (n == 0) log_manifest(source = "DB1C", period = ym, url = "manual", local_file = NA,
                           status = "MISSING", bytes = NA, md5 = NA, retrieved_at = NA,
                           rows_total = NA, rows_pr = NA)
}
same_md5 <- db1c_month_files |> distinct(file, file_md5) |> count(file_md5) |> filter(n > 1)
log_ok("DB1C no byte-identical duplicate files", "DB1C", nrow(same_md5) == 0,
       if (nrow(same_md5)) paste(same_md5$file_md5, collapse = "; ") else "")

# ---- 3. T-100 Domestic Segment, All Carriers (manual download) ---------------
T100_REQ <- c("YEAR", "MONTH", "ORIGIN", "DEST", "ORIGIN_STATE_ABR", "DEST_STATE_ABR",
              "CLASS", "UNIQUE_CARRIER", "DEPARTURES_SCHEDULED", "DEPARTURES_PERFORMED",
              "SEATS", "PASSENGERS")
T100_OPT <- c("ORIGIN_AIRPORT_ID", "DEST_AIRPORT_ID", "DEST_CITY_NAME", "AIRCRAFT_TYPE",
              "CARRIER_NAME", "DISTANCE")

t100_files <- dir_ls(path(RAW, "t100"), regexp = "\\.(csv|zip)$", fail = FALSE)
t100_month_rows <- tibble(YEAR = numeric(), MONTH = numeric(), rows = integer(), file = character())

read_t100 <- function(f) {
  hdr <- toupper(names(read_csv(f, n_max = 0, show_col_types = FALSE)))
  if (!check_schema("T100", f, hdr, T100_REQ, T100_OPT)) return(NULL)
  d <- read_csv(f, show_col_types = FALSE, progress = FALSE) |>
    rename_with(toupper) |>
    select(any_of(c(T100_REQ, T100_OPT))) |>
    filter(YEAR %in% SPIKE_T100_YEARS)
  # National row counts per month: the basis for missing/partial/complete. [P06, F05]
  t100_month_rows <<- bind_rows(t100_month_rows,
    count(d, YEAR, MONTH, name = "rows") |> mutate(file = path_file(f)))
  rows_total <- nrow(d)
  d <- filter(d, ORIGIN_STATE_ABR == PR_STATE | DEST_STATE_ABR == PR_STATE)
  yrs <- sort(unique(d$YEAR))
  log_manifest(source = "T100",
               period = if (length(yrs)) paste(yrs, collapse = ",") else "none in manifest",
               url = "manual: TranStats T-100 Domestic Segment (All Carriers)",
               local_file = as.character(f),
               status = if (length(yrs)) "acquired" else "ignored (no manifest years)",
               bytes = bytes_of(f), md5 = md5(f),
               retrieved_at = stamp(file_info(f)$modification_time),
               rows_total = rows_total, rows_pr = nrow(d))
  d
}
t100 <- map_dfr(t100_files, read_t100)

# Month-level completeness [F02, F05]
latest_y <- as.integer(substr(T100_EXPECTED_LATEST, 1, 4))
latest_m <- as.integer(substr(T100_EXPECTED_LATEST, 6, 7))
t100_months <- expand_grid(YEAR = SPIKE_T100_YEARS, MONTH = 1:12) |>
  mutate(expected_released = YEAR < latest_y | (YEAR == latest_y & MONTH <= latest_m)) |>
  left_join(t100_month_rows |> group_by(YEAR, MONTH) |>
              summarise(rows = sum(rows), n_files = n_distinct(file), .groups = "drop"),
            by = c("YEAR", "MONTH")) |>
  group_by(YEAR) |>
  mutate(year_median_rows = median(rows, na.rm = TRUE)) |>
  ungroup() |>
  mutate(source_status = case_when(
    !expected_released & is.na(rows) ~ "not yet released",
    is.na(rows)                      ~ "missing in source",
    n_files > 1                      ~ "duplicated across files",
    rows < THRESH$partial_month * year_median_rows ~ "partial (row count low)",
    TRUE                             ~ "complete"))

log_ok("T-100 every released manifest month present", "T100",
       !any(t100_months$source_status == "missing in source"),
       paste(with(filter(t100_months, source_status == "missing in source"),
                  sprintf("%d-%02d", YEAR, MONTH)), collapse = "; "))
log_ok("T-100 no month supplied by more than one file", "T100",
       !any(t100_months$source_status == "duplicated across files"),
       paste(with(filter(t100_months, source_status == "duplicated across files"),
                  sprintf("%d-%02d", YEAR, MONTH)), collapse = "; "))
log_ok("T-100 no partial months", "T100",
       !any(t100_months$source_status == "partial (row count low)"),
       paste(with(filter(t100_months, source_status == "partial (row count low)"),
                  sprintf("%d-%02d", YEAR, MONTH)), collapse = "; "))

for (yr in setdiff(SPIKE_T100_YEARS, unique(t100_month_rows$YEAR))) {
  log_manifest(source = "T100", period = yr, url = "manual", local_file = NA,
               status = "MISSING", bytes = NA, md5 = NA, retrieved_at = NA,
               rows_total = NA, rows_pr = NA)
}

# ---- 4. CPI-U all items, NSA, direct from BLS (CUUR0000SA0) --------------------
# 0A-5: acquired from BLS, not FRED. Same series and processing; see
# decisions/2026-12-10_cpi_source_bls.md. Helpers in R/functions/cpi.R.
cpi_file <- path(RAW, "cpi", glue("{BLS_CPI_SERIES}_{Sys.Date()}.txt"))
if (!file_exists(cpi_file)) download_bls_cpi(cpi_file)
cpi_files <- dir_ls(path(RAW, "cpi"), glob = glue("*{BLS_CPI_SERIES}_*.txt"), fail = FALSE)
cpi_monthly <- NULL
cpi_q <- NULL
if (length(cpi_files)) {
  cpi_file <- sort(cpi_files, decreasing = TRUE)[1]    # newest pull
  log_manifest(source = "CPI", period = paste0(format(CPI_START, "%Y-%m"), "+"),
               url = BLS_CPI_URL,
               local_file = as.character(cpi_file), status = "acquired",
               bytes = bytes_of(cpi_file), md5 = md5(cpi_file),
               retrieved_at = stamp(file_info(cpi_file)$modification_time),
               rows_total = NA, rows_pr = NA)
  cpi_proc    <- process_cpi(read_bls_cpi(cpi_file), CPI_START, CPI_BASE_YEAR)
  cpi_monthly <- cpi_proc$monthly
  cpi_base    <- cpi_proc$base
  cpi_q       <- cpi_proc$q
} else {
  log_manifest(source = "CPI", period = "2010+", url = BLS_CPI_URL, local_file = NA,
               status = "MISSING", bytes = NA, md5 = NA, retrieved_at = NA,
               rows_total = NA, rows_pr = NA)
}

# ---- Manifest + schema outputs; stop on hard failures [P11, P13, F07] ----------
manifest <- bind_rows(manifest_log) |> mutate(phase = PHASE)
schema   <- bind_rows(schema_log)
write_csv(manifest, path(OUT, "acquisition_manifest.csv"))
write_csv(schema,   path(OUT, "schema_validation.csv"))
if (nrow(schema) && any(schema$status == "FAIL" & schema$context == "source file")) {
  print(filter(schema, status == "FAIL"))
  fail_run("Schema validation failed on a source file. See schema_validation.csv")
}
if (nrow(t100) == 0) fail_run("No T-100 data for the manifest years: airport discovery is impossible.")
if (nrow(db1b) == 0) fail_run("No DB1B quarters acquired: the historical fare era can't be assessed.")
if (is.null(cpi_monthly)) fail_run("No CPI file available: real fares can't be computed.")

# ---- 5. Airport discovery from T-100 [P01, P02] --------------------------------
t100_inbound_all <- t100 |>
  filter(ORIGIN_STATE_ABR %in% MAINLAND, DEST_STATE_ABR == PR_STATE)

airport_discovery <- t100_inbound_all |>
  mutate(service = case_when(
    CLASS == PAX_CLASS & SEATS > 0     ~ "scheduled passenger (included)",
    CLASS == PAX_CLASS                 ~ "class F, zero seats (excluded)",
    CLASS %in% names(EXCLUDED_CLASSES) ~ paste0(EXCLUDED_CLASSES[CLASS], " (excluded)"),
    TRUE                               ~ paste0("class ", CLASS, " (excluded)"))) |>
  group_by(airport = DEST, YEAR, service) |>
  summarise(departures    = sum(DEPARTURES_PERFORMED, na.rm = TRUE),
            seats         = sum(SEATS, na.rm = TRUE),
            passengers    = sum(PASSENGERS, na.rm = TRUE),
            carriers      = n_distinct(UNIQUE_CARRIER),
            months_served = n_distinct(MONTH),
            .groups = "drop") |>
  left_join(PR_AIRPORT_REF, by = "airport") |>
  relocate(airport_name, .after = airport) |>
  arrange(airport, YEAR, service)

eligible_airports <- airport_discovery |>
  filter(service == "scheduled passenger (included)", passengers > 0) |>
  distinct(airport) |> pull(airport) |> sort()

airport_discovery <- airport_discovery |>
  mutate(qualifies = airport %in% eligible_airports,
         note = "Provisional: 0A scans spike years only; 0B scans every year 2010+")
write_csv(airport_discovery, path(OUT, "airport_discovery.csv"))
if (length(eligible_airports) == 0) fail_run("No PR airport has scheduled passenger service from the mainland in the spike years.")

t100_pax <- t100_inbound_all |>
  filter(CLASS == PAX_CLASS, SEATS > 0, DEST %in% eligible_airports)

# ---- 6. Harmonize fare records; key uniqueness [P02, P04, F02] -----------------
db1c_valid <- function(v, rule) switch(rule,
  documented_v1  = v %in% "1",
  provisional_v0 = v %in% "0",
  floor_only     = rep(TRUE, length(v)))

std_db1b <- db1b |>
  transmute(era = "DB1B", key = paste(Year, Quarter, MktID, sep = "|"), Year, Quarter,
            Month = NA_integer_, Origin, Dest, OriginState, DestState, Passengers,
            fare = MktFare, valid_flag = BulkFare == 0)
std_db1c <- if (nrow(db1c)) db1c |>
  transmute(era = "DB1C", key = as.character(MktID), Year = RpYear, Quarter = RpQuarter,
            Month = RpMonth, Origin, Dest, OriginState, DestState, Passengers,
            fare = MktAmount, v_yield = V_Yield,
            valid_flag = db1c_valid(V_Yield, DB1C_VALIDITY_RULE)) else NULL

od <- bind_rows(std_db1b, std_db1c)

# DB1B: MktID within reporting period. DB1C: MktID carries a year/month prefix.
dup_keys <- od |> count(era, key) |> filter(n > 1)
for (e in unique(od$era)) {
  n <- sum(dup_keys$era == e)
  log_ok(glue("{e} market keys unique"), e, n == 0,
         if (n) glue("{n} keys repeated, e.g. {paste(head(dup_keys$key[dup_keys$era == e], 3), collapse = ', ')}") else "")
}
# T-100 has no documented single-row key in this extract; exact duplicates are
# reported (non-blocking) and must be explained in 0B.
t100_dup <- sum(duplicated(t100))
integrity_log[[length(integrity_log) + 1]] <- tibble(
  check = "T-100 exact duplicate rows", source = "T100", value = as.character(t100_dup),
  blocking = FALSE, status = if (t100_dup == 0) "PASS" else "WARN",
  detail = "Non-blocking in 0A: no documented row key; explain in 0B")

od <- od |>
  mutate(direction = case_when(
           OriginState %in% MAINLAND & DestState == PR_STATE & Dest %in% eligible_airports   ~ "inbound",
           DestState %in% MAINLAND & OriginState == PR_STATE & Origin %in% eligible_airports ~ "outbound",
           TRUE ~ "out of scope"),
         pr_airport = if_else(direction == "outbound", Origin, Dest),
         mainland_airport = if_else(direction == "outbound", Dest, Origin),
         period_q = sprintf("%dQ%d", Year, Quarter),
         sample_rate = unname(SAMPLE_RATE[era]))

# ---- 7. Exclusions, in records AND passengers [P14, F04] -----------------------
step_tally <- function(d, step) d |>
  group_by(era) |>
  summarise(step, records = n(), passengers = sum(pmax(Passengers, 0), na.rm = TRUE),
            .groups = "drop")

s0 <- od
s1 <- filter(s0, direction %in% c("inbound", "outbound"))
s2 <- filter(s1, !is.na(Passengers), Passengers > 0)        # valid positive weights [F04]
s3 <- filter(s2, valid_flag %in% TRUE)
s4 <- filter(s3, !is.na(fare), fare >= THRESH$min_fare)

fare_exclusions <- bind_rows(
  step_tally(s0, "0 all records touching a PR airport"),
  step_tally(s1, "1 in geographic scope (mainland <-> qualifying PR airport)"),
  step_tally(s2, "2 valid passenger weight (non-missing, > 0)"),
  step_tally(s3, glue("3 era validity screen (DB1B BulkFare == 0; DB1C {DB1C_VALIDITY_RULE})")),
  step_tally(s4, glue("4 fare >= ${THRESH$min_fare}"))) |>
  arrange(era, step) |>
  group_by(era) |>
  mutate(records_dropped    = lag(records) - records,
         passengers_dropped = lag(passengers) - passengers,
         pct_pax_dropped    = round(100 * passengers_dropped / lag(passengers), 2)) |>
  ungroup()
invalid_weights <- s1 |> filter(is.na(Passengers) | Passengers <= 0) |> count(era, name = "rows")
fare_exclusions <- fare_exclusions |>
  left_join(invalid_weights |> mutate(step = "2 valid passenger weight (non-missing, > 0)"),
            by = c("era", "step")) |>
  rename(invalid_weight_rows = rows)
write_csv(fare_exclusions, path(OUT, "fare_exclusions.csv"))

# ---- 8. CPI deflation [P09, F05] -------------------------------------------------
fares <- s4 |>
  left_join(cpi_q, by = c("Year", "Quarter")) |>
  mutate(fare_real = fare * cpi_base / cpi_q)

# ---- 9. Fare coverage on the EXPECTED airport-quarter grid [F01] ---------------
expected_periods <- bind_rows(
  SPIKE_DB1B |> transmute(era = "DB1B", Year = year, Quarter = quarter),
  SPIKE_DB1C_MONTHS |> transmute(era = "DB1C", Year = year, Quarter = (month - 1) %/% 3 + 1) |>
    distinct()) |>
  mutate(period_q = sprintf("%dQ%d", Year, Quarter))

# Is the source for each expected period fully present?
db1b_ok_periods <- manifest |> filter(source == "DB1B", str_detect(status, "^acquired")) |> pull(period)
db1c_ok_q <- {
  months_ok <- intersect(target_ym, month_supply$ym[month_supply$n_files == 1])
  SPIKE_DB1C_MONTHS |> mutate(ym = year * 100 + month, q = sprintf("%dQ%d", year, (month - 1) %/% 3 + 1)) |>
    group_by(q) |> summarise(all_ok = all(ym %in% months_ok), .groups = "drop") |>
    filter(all_ok) |> pull(q)
}

fare_stats <- fares |>
  group_by(direction, era, period_q, pr_airport) |>
  summarise(records          = n(),
            sampled_pax      = sum(Passengers),
            est_pax          = sum(Passengers) / first(sample_rate),
            mean_fare        = weighted.mean(fare, Passengers),
            median_fare      = wquantile(fare, Passengers, 0.50),
            p25_fare         = wquantile(fare, Passengers, 0.25),
            p75_fare         = wquantile(fare, Passengers, 0.75),
            mean_fare_real   = weighted.mean(fare_real, Passengers),
            median_fare_real = wquantile(fare_real, Passengers, 0.50),
            cpi_imputed      = any(cpi_q_has_imputed %in% TRUE),
            cpi_complete     = all(!is.na(cpi_q)),
            .groups = "drop")

fare_coverage <- expand_grid(expected_periods, pr_airport = eligible_airports,
                             direction = c("inbound", "outbound")) |>
  left_join(fare_stats, by = c("direction", "era", "period_q", "pr_airport")) |>
  mutate(source_complete = if_else(era == "DB1B", period_q %in% db1b_ok_periods,
                                   period_q %in% db1c_ok_q),
         records = coalesce(records, 0L), sampled_pax = coalesce(sampled_pax, 0),
         status = case_when(
           !source_complete                          ~ "missing source data",
           records == 0                              ~ "no eligible fare observations",
           sampled_pax < THRESH$min_pax_quarter      ~ "insufficient sample",
           TRUE                                      ~ "supported"),
         real_fare_status = case_when(
           status != "supported"        ~ NA_character_,
           cpi_complete %in% TRUE       ~ if_else(cpi_imputed %in% TRUE, "computed (CPI month imputed)", "computed"),
           TRUE                         ~ "not computed: CPI quarter incomplete"),
         population = if_else(direction == "inbound", "primary", "sensitivity"),
         validity_rule = if_else(era == "DB1C",
                                 paste0(DB1C_VALIDITY_RULE, " (PROVISIONAL; unresolved)"),
                                 "BulkFare == 0"),
         real_dollars = glue("{CPI_BASE_YEAR} USD")) |>
  arrange(direction, pr_airport, era, period_q)
write_csv(fare_coverage, path(OUT, "fare_coverage.csv"))

route_coverage <- fares |>
  filter(direction == "inbound") |>
  group_by(era, period_q, mainland_airport, pr_airport) |>
  summarise(records = n(), sampled_pax = sum(Passengers),
            mean_fare = weighted.mean(fare, Passengers), .groups = "drop") |>
  mutate(meets_quarter_threshold = sampled_pax >= THRESH$min_pax_quarter) |>
  arrange(pr_airport, period_q, desc(sampled_pax))
write_csv(route_coverage, path(OUT, "route_coverage.csv"))

PROBS <- c(0.01, 0.05, 0.25, 0.50, 0.75, 0.95, 0.99)
fare_distribution <- fares |>
  filter(direction == "inbound") |>
  group_by(era, period_q, pr_airport) |>
  group_modify(\(d, k) {
    q <- wquantile(d$fare, d$Passengers, PROBS)
    tibble(stat = c(paste0("p", PROBS * 100), "max", "share_pax_below_50", "share_pax_above_1500"),
           value = c(q, max(d$fare),
                     sum(d$Passengers[d$fare < 50]) / sum(d$Passengers),
                     sum(d$Passengers[d$fare > 1500]) / sum(d$Passengers)))
  }) |> ungroup()
write_csv(fare_distribution, path(OUT, "fare_distribution.csv"))

# ---- 10. Access coverage: missing vs zero [P06, F05] ---------------------------
access_monthly <- t100_pax |>
  group_by(YEAR, MONTH, DEST) |>
  summarise(departures_scheduled = sum(DEPARTURES_SCHEDULED, na.rm = TRUE),
            departures_performed = sum(DEPARTURES_PERFORMED, na.rm = TRUE),
            seats           = sum(SEATS, na.rm = TRUE),
            passengers      = sum(PASSENGERS, na.rm = TRUE),
            carriers        = n_distinct(UNIQUE_CARRIER),
            origin_airports = n_distinct(ORIGIN),
            .groups = "drop")

access_coverage <- expand_grid(YEAR = SPIKE_T100_YEARS, MONTH = 1:12, DEST = eligible_airports) |>
  left_join(select(t100_months, YEAR, MONTH, source_status), by = c("YEAR", "MONTH")) |>
  left_join(access_monthly, by = c("YEAR", "MONTH", "DEST")) |>
  mutate(status = case_when(
           source_status != "complete" ~ source_status,   # missing / partial / duplicated / not yet released
           is.na(seats)                ~ "zero service",   # complete month, no qualifying flights
           TRUE                        ~ "service"),
         across(c(departures_scheduled, departures_performed, seats, passengers,
                  carriers, origin_airports),
                \(x) if_else(status == "zero service", 0, x)),   # zeros ONLY when source is complete
         seats_per_departure = seats / departures_performed,
         load_factor         = passengers / seats,
         completion_ratio    = departures_performed / departures_scheduled) |>
  rename(pr_airport = DEST)
write_csv(access_coverage, path(OUT, "access_coverage.csv"))

# ---- 11. Missing periods across sources [P06] ----------------------------------
missing_periods <- bind_rows(
  manifest |> filter(str_detect(status, "MISSING|FAILED")) |>
    transmute(source, period, reason = status),
  t100_months |> filter(!source_status %in% c("complete")) |>
    transmute(source = "T100", period = sprintf("%d-%02d", YEAR, MONTH), reason = source_status),
  cpi_monthly |> filter(imputed) |>
    transmute(source = "CPI", period = format(date, "%Y-%m"),
              reason = "not published; linearly interpolated and flagged"),
  cpi_q |> filter(cpi_months < 3) |>
    transmute(source = "CPI", period = sprintf("%dQ%d", Year, Quarter),
              reason = glue("quarter has {cpi_months} of 3 months; real fares not computed")))
write_csv(missing_periods, path(OUT, "missing_periods.csv"))

# ---- 12. Series-break diagnostics [P08] ----------------------------------------
inb <- filter(fare_coverage, direction == "inbound")
get_q <- function(p, col) inb |> filter(period_q == p) |> select(pr_airport, !!col := mean_fare_real)

series_break <- reduce(list(get_q("2024Q2", "real_2024Q2"), get_q("2024Q3", "real_2024Q3"),
                            get_q("2025Q2", "real_2025Q2"), get_q("2025Q3", "real_2025Q3")),
                       full_join, by = "pr_airport") |>
  mutate(hist_step_pct_2024  = 100 * (real_2024Q3 / real_2024Q2 - 1),   # within DB1B
         cross_step_pct_2025 = 100 * (real_2025Q3 / real_2025Q2 - 1),   # DB1B -> DB1C
         step_gap_pp         = cross_step_pct_2025 - hist_step_pct_2024,
         yoy_q3_pct_crossera = 100 * (real_2025Q3 / real_2024Q3 - 1),
         interpretation = "Informational in 0A: one historical pair only. Decision in 0B.")
if (nrow(db1c) && "Break_LegacyLogic" %in% names(db1c)) {
  legacy <- db1c |>
    filter(OriginState %in% MAINLAND, DestState == PR_STATE) |>
    group_by(pr_airport = Dest) |>
    summarise(db1c_legacy_break_values = paste(names(table(Break_LegacyLogic, useNA = "ifany")),
                                               round(prop.table(table(Break_LegacyLogic, useNA = "ifany")), 3),
                                               sep = "=", collapse = "; "), .groups = "drop")
  series_break <- left_join(series_break, legacy, by = "pr_airport")
}
write_csv(series_break, path(OUT, "series_break_diagnostics.csv"))

reporting_vs_travel <- if (nrow(db1c)) {
  db1c |>
    filter(OriginState %in% MAINLAND, DestState == PR_STATE, Dest %in% eligible_airports,
           Passengers > 0, db1c_valid(V_Yield, DB1C_VALIDITY_RULE), MktAmount >= THRESH$min_fare) |>
    group_by(reporting = sprintf("%dQ%d", RpYear, RpQuarter),
             travel    = sprintf("%dQ%d", SchFlYear, SchFlQuarter)) |>
    summarise(passengers = sum(Passengers), mean_fare = weighted.mean(MktAmount, Passengers),
              .groups = "drop") |>
    group_by(reporting) |>
    mutate(share_of_reporting_qtr = passengers / sum(passengers)) |>
    ungroup()
} else tibble(note = "No DB1C data loaded")
write_csv(reporting_vs_travel, path(OUT, "reporting_vs_travel_period.csv"))

# DB1C under each validity rule, inbound, same geography/weight/floor screens.
db1c_validity_sensitivity <- if (nrow(db1c)) {
  base_in <- db1c |>
    filter(OriginState %in% MAINLAND, DestState == PR_STATE, Dest %in% eligible_airports,
           !is.na(Passengers), Passengers > 0)
  bind_rows(
    base_in |> count(pr_airport = Dest, v_yield = coalesce(V_Yield, "<blank>"), wt = Passengers,
                     name = "passengers") |> mutate(view = "raw V_Yield values (before floor)"),
    map_dfr(names(DB1C_VALIDITY_RULES), \(rule) base_in |>
      filter(db1c_valid(V_Yield, rule), MktAmount >= THRESH$min_fare) |>
      group_by(pr_airport = Dest) |>
      summarise(passengers  = sum(Passengers),
                mean_fare   = weighted.mean(MktAmount, Passengers),
                median_fare = wquantile(MktAmount, Passengers, 0.5), .groups = "drop") |>
      mutate(view = rule, rule_definition = DB1C_VALIDITY_RULES[[rule]],
             in_use = rule == DB1C_VALIDITY_RULE)))
} else tibble(note = "No DB1C data loaded")
write_csv(db1c_validity_sensitivity, path(OUT, "db1c_validity_sensitivity.csv"))

# ---- 13. Source reconciliation (diagnostic, aligned direction) [P10] ----------
t100_q <- t100_pax |>
  mutate(Quarter = (MONTH - 1) %/% 3 + 1) |>
  group_by(Year = YEAR, Quarter, pr_airport = DEST) |>
  summarise(t100_inbound_pax = sum(PASSENGERS), .groups = "drop")

source_reconciliation <- inb |>
  filter(status == "supported") |>
  select(era, period_q, Year, Quarter, pr_airport, sampled_pax, est_pax) |>
  left_join(t100_q, by = c("Year", "Quarter", "pr_airport")) |>
  mutate(survey_to_t100_ratio = est_pax / t100_inbound_pax,
         note = paste("Diagnostic only. Survey = mainland-origin O&D journeys to PR;",
                      "T-100 = all passengers on nonstop mainland->PR flights. Track stability, not level."))
write_csv(source_reconciliation, path(OUT, "source_reconciliation.csv"))

# ---- 14. CPI validation [P09, F05] -----------------------------------------------
cpi_validation <- cpi_q |>
  mutate(period_q = sprintf("%dQ%d", Year, Quarter),
         needed_by_spike = period_q %in% expected_periods$period_q,
         usable = cpi_months == 3) |>
  select(period_q, cpi_months, usable, cpi_q_has_imputed, needed_by_spike) |>
  bind_rows(tibble(period_q = setdiff(expected_periods$period_q, sprintf("%dQ%d", cpi_q$Year, cpi_q$Quarter)),
                   cpi_months = 0L, usable = FALSE, cpi_q_has_imputed = NA, needed_by_spike = TRUE)) |>
  mutate(series = glue("{BLS_CPI_SERIES} (BLS)"),
         base = glue("{CPI_BASE_YEAR} annual average = {round(cpi_base, 3)}"),
         imputed_months = paste(format(cpi_monthly$date[cpi_monthly$imputed], "%Y-%m"), collapse = "; "))
write_csv(cpi_validation, path(OUT, "cpi_validation.csv"))
cpi_spike_ok <- all(cpi_validation$usable[cpi_validation$needed_by_spike])
log_ok("CPI: three monthly values for every spike quarter", "CPI", cpi_spike_ok,
       paste(cpi_validation$period_q[cpi_validation$needed_by_spike & !cpi_validation$usable], collapse = "; "))

integrity <- bind_rows(integrity_log)
write_csv(integrity, path(OUT, "integrity_checks.csv"))

# ---- 15. Six standing diagnostic checks [P10] ----------------------------------
six <- list(
  field_arithmetic = tibble(
    check = c("survey rows with Passengers missing or <= 0 (excluded at step 2)",
              "DB1C rows with Passengers != 1",
              "T-100 pax rows with PASSENGERS > SEATS",
              "T-100 pax rows with SEATS > 0 but DEPARTURES_PERFORMED == 0",
              "negative fares"),
    value = c(sum(is.na(od$Passengers) | od$Passengers <= 0),
              sum(od$era == "DB1C" & od$Passengers != 1, na.rm = TRUE),
              sum(t100_pax$PASSENGERS > t100_pax$SEATS, na.rm = TRUE),
              sum(t100_pax$DEPARTURES_PERFORMED == 0, na.rm = TRUE),
              sum(od$fare < 0, na.rm = TRUE))),
  na_meaning = od |> group_by(era) |>
    summarise(fare_NA = sum(is.na(fare)), fare_zero = sum(fare == 0, na.rm = TRUE),
              passengers_NA = sum(is.na(Passengers)), validity_NA = sum(is.na(valid_flag)),
              state_blank = sum(is.na(OriginState) | OriginState == "" |
                                is.na(DestState) | DestState == ""),
              .groups = "drop"),
  coverage = inb |> select(era, period_q, pr_airport, records, sampled_pax, status),
  provenance = manifest |> select(source, period, status, md5, retrieved_at),
  tails = fare_distribution |> filter(stat %in% c("p01", "p99", "max", "share_pax_above_1500")) |>
    pivot_wider(names_from = stat, values_from = value),
  reconciliation = source_reconciliation |> select(era, period_q, pr_airport, survey_to_t100_ratio),
  integrity = integrity |> select(check, status, detail)
)

cat("\n================ PGH PHASE 0A — SIX STANDING CHECKS (+ integrity) ================\n")
iwalk(six, \(tbl, nm) { cat("\n---", toupper(nm), "---\n"); print(tbl, n = 60) })

# ---- 16. Technical feasibility verdict [P12, F01, F02, F05, F06] ---------------
runtime_min <- round(as.numeric(difftime(Sys.time(), t_start, units = "mins")), 1)
disk_mb <- round(sum(as.numeric(file_size(dir_ls(c(RAW, INTERIM), recurse = TRUE, type = "file")))) / 1e6, 1)

airport_fare_status <- inb |>
  group_by(pr_airport) |>
  summarise(expected = n(),
            supported = sum(status == "supported"),
            insufficient = sum(status == "insufficient sample"),
            no_obs = sum(status == "no eligible fare observations"),
            missing_src = sum(status == "missing source data"), .groups = "drop") |>
  mutate(summary = glue("{pr_airport}: {supported}/{expected} supported",
                        "{if_else(insufficient > 0, paste0(', ', insufficient, ' insufficient'), '')}",
                        "{if_else(no_obs > 0, paste0(', ', no_obs, ' no observations'), '')}",
                        "{if_else(missing_src > 0, paste0(', ', missing_src, ' missing source'), '')}"))
sju <- filter(airport_fare_status, pr_airport == "SJU")
others <- filter(airport_fare_status, pr_airport != "SJU")

integrity_fail <- integrity |> filter(status == "FAIL")
gates <- tribble(~gate, ~status, ~evidence,
  "G1 Acquisition",
    if (!any(str_detect(manifest$status, "MISSING|FAILED"))) "PASS" else "FAIL",
    glue("{sum(str_detect(manifest$status, '^acquired'))} acquired entries; ",
         "{sum(str_detect(manifest$status, 'MISSING|FAILED'))} missing/failed; acquisition_manifest.csv"),
  "G2 Schema",
    if (nrow(schema) && all(schema$status[schema$context == "source file"] == "PASS")) "PASS" else "FAIL",
    glue("{sum(schema$status == 'FAIL' & schema$context == 'source file')} source-file failures; ",
         "{sum(schema$status == 'FAIL' & schema$context == 'cache')} rejected caches; schema_validation.csv"),
  "G3 Airport discovery",
    "PASS",
    glue("Qualifying (passenger service): {paste(eligible_airports, collapse = ', ')}; airport_discovery.csv"),
  "G4 Fare sample: SJU, every expected quarter",
    if (nrow(sju) == 1 && sju$supported == sju$expected) "PASS" else "FAIL",
    if (nrow(sju)) sju$summary else "SJU did not qualify",
  "G4b Fare sample: other airports",
    if (nrow(others) == 0 || all(others$supported == others$expected)) "PASS" else
      if (any(others$missing_src > 0)) "FAIL" else "CONDITIONAL",
    if (nrow(others)) paste(others$summary, collapse = "; ") else "none",
  "G5 Access periods",
    if (all(t100_months$source_status %in% c("complete", "not yet released"))) "PASS" else "FAIL",
    glue("Months: {paste(names(table(t100_months$source_status)), table(t100_months$source_status), sep = ' = ', collapse = ', ')}; access_coverage.csv"),
  "G6 CPI",
    if (cpi_spike_ok) "PASS" else "FAIL",
    "Every spike quarter needs three monthly values; cpi_validation.csv",
  "G9 Integrity (keys, duplicate files, period matches)",
    if (nrow(integrity_fail) == 0) "PASS" else "FAIL",
    if (nrow(integrity_fail)) paste(integrity_fail$check, collapse = "; ") else "integrity_checks.csv",
  "G10 DB1C fare validity",
    "UNRESOLVED",
    glue("Provisional screen {DB1C_VALIDITY_RULE}; documented rule kept as sensitivity. ",
         "decisions/2026-12-10_db1c_v_yield.md; db1c_validity_sensitivity.csv"),
  "G7 Series break",
    "INFO",
    "series_break_diagnostics.csv, reporting_vs_travel_period.csv (decided in 0B)",
  "G8 Practicality",
    "INFO",
    glue("Runtime {runtime_min} min; data on disk {disk_mb} MB"))

blocking <- c("G1 Acquisition", "G2 Schema", "G5 Access periods", "G6 CPI",
              "G9 Integrity (keys, duplicate files, period matches)",
              "G4 Fare sample: SJU, every expected quarter")
st <- setNames(gates$status, gates$gate)
verdict <- case_when(
  any(st[blocking] == "FAIL")                        ~ "NOT READY",
  st["G4b Fare sample: other airports"] == "FAIL"    ~ "NOT READY",
  st["G4b Fare sample: other airports"] == "CONDITIONAL" ~ "CONDITIONAL GO to 0B",
  TRUE                                               ~ "GO to 0B")
failed <- gates$gate[gates$status == "FAIL"]

md <- c(
  "# PGH · Phase 0A gate assessment", "",
  glue("Generated {format(Sys.time(), '%Y-%m-%d %H:%M %Z')} by R/00_phase0a_spike.R (script {SCRIPT_VERSION}; DB1B cache {PROCESSING_VERSION})"), "",
  "**Gate question:** Is full data acquisition justified?", "",
  glue("## Technical feasibility verdict: {verdict}"), "",
  if (length(failed)) glue("Failed gates: {paste(failed, collapse = '; ')}.") else "No gate failed.", "",
  "> **This is not project authorization.** Formal authorization also requires separate",
  "> project authorization checks, closed with evidence outside this repository.", "",
  "> **DB1C fare validity is UNRESOLVED.** DB1C fares in these outputs use the provisional",
  glue("> screen `{DB1C_VALIDITY_RULE}` (decisions/2026-12-10_db1c_v_yield.md). They support"),
  "> feasibility diagnostics only, not DB1C fare conclusions or cross-era comparison.", "",
  "Verdict rule: _PLAN.md §7. Thresholds were predeclared; this file does not change them.", "",
  "| Gate | Status | Evidence |", "|---|---|---|",
  glue("| {gates$gate} | {gates$status} | {gates$evidence} |"), "",
  "## Scope applied",
  glue("- Origin: 50 states + DC. Destination: PR airports qualifying on T-100 passenger service ({paste(eligible_airports, collapse = ', ')})."),
  "- Passenger service only: T-100 class F with seats > 0. Cargo (G), charters (L, P) and private aviation excluded.",
  "- Inbound is the primary population; outbound is reported as sensitivity.",
  glue("- T-100 expected latest released month (predeclared): {T100_EXPECTED_LATEST}."), "",
  "## Not decided by this script",
  "- Separate project authorization checks.",
  "- Comparison with BTS published totals for an identical population (manual step in 0B).",
  "- Cross-era fare comparability (0B, with every historical Q2->Q3 pair).",
  "- $25 fare floor sensitivity (0B).",
  "- DB1C V_Yield meaning (pending BTS clarification).",
  "- Airport eligibility is provisional until 0B scans every year.")
writeLines(md, GATE_FILE)

cat("\n================ TECHNICAL FEASIBILITY VERDICT:", verdict, "================\n")
print(gates, n = Inf)
cat("\nNot project authorization: separate project authorization checks must close.\n")
cat("Outputs in", OUT, "\n")
