# =============================================================================
# PGH · Phase 0B S4 acquisition tests (offline, synthetic data)
# Run from the project root:   Rscript tests/phase0b/run_acquisition_tests.R
#
# Each scenario runs in its own temp project folder with a fake BTS/BLS mirror
# (no network). Caches use RDS when arrow is unavailable. Nothing touches the
# real data/, outputs/ or register.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(glue) })
ROOT <- normalizePath(".")
results <- list()
check <- function(id, scenario, ok, detail = "") {
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (isTRUE(ok)) "PASS" else "FAIL",
                                           detail = as.character(detail))
}

new_project <- function() {
  d <- path(tempdir(), paste0("pgh_acq_", sample.int(1e8, 1)))
  dir_create(path(d, c("data/raw/db1b", "data/raw/db1c", "data/interim", "decisions/evidence", "mirror")))
  old <- setwd(d)
  for (f in c("R/functions/provenance.R", "R/functions/cpi.R", "R/functions/acquire_0b.R"))
    sys.source(path(ROOT, f), envir = globalenv())
  if (!requireNamespace("arrow", quietly = TRUE)) {
    assign("write_cache", function(x, p) saveRDS(x, p), globalenv())
    assign("read_cache",  function(p) readRDS(p), globalenv())
  }
  list(dir = d, old = old)
}
done_project <- function(p) setwd(p$old)

zip_csv <- function(df, zipname, dir = "mirror", inner = sub("\\.zip$", "", zipname)) {
  inner <- if (grepl("\\.csv$", inner)) inner else paste0(inner, ".csv")
  write_csv(df, path(dir, inner), na = "")
  old <- setwd(dir); on.exit(setwd(old))
  utils::zip(zipname, inner, flags = "-q"); file_delete(inner)
  path(dir, zipname)
}
mirror_fetch <- function(counter = new.env()) {
  counter$n <- 0
  f <- function(url, destfile, ...) {
    counter$n <- counter$n + 1
    src <- path("mirror", basename(url))
    if (!file_exists(src)) stop("not in mirror")
    file_copy(src, destfile, overwrite = TRUE); 0L
  }
  attr(f, "counter") <- counter; f
}
db1b_df <- function(y, q, n = 6, drop = NULL, year_override = NULL) {
  d <- tibble(MktID = sprintf("%d%d%04d", y, q, 1:n), Year = y, Quarter = q,
              Origin = rep(c("JFK", "SJU", "ORD"), length.out = n),
              Dest = rep(c("SJU", "MCO", "BQN"), length.out = n),
              OriginState = rep(c("NY", "CA", "IL"), length.out = n),
              DestState = rep(c("PR", "FL", "PR"), length.out = n),
              OriginAirportID = "1", DestAirportID = "2", Passengers = 1, BulkFare = 0,
              MktCoupons = 1, MktFare = 200)
  if (!is.null(year_override)) d$Year[1] <- year_override
  if (!is.null(drop)) d <- select(d, -all_of(drop))
  d
}
db1c_df <- function(ym, n = 6, dup = FALSE, bad_prefix = FALSE, second_month = FALSE) {
  y <- ym %/% 100; m <- ym %% 100
  d <- tibble(MktID = sprintf("%06d%06d", ym, 1:n), RpYear = y, RpQuarter = (m - 1) %/% 3 + 1, RpMonth = m,
              SchFlYear = y, SchFlQuarter = (m - 1) %/% 3 + 1, SchFlMonth = m,
              Origin = rep(c("JFK", "SJU", "ATL"), length.out = n),
              Dest = rep(c("SJU", "MCO", "PSE"), length.out = n),
              OriginState = rep(c("NY", "CA", "GA"), length.out = n),
              DestState = rep(c("PR", "FL", "PR"), length.out = n),
              OriginAirportID = "1", DestAirportID = "2", Passengers = 1,
              MktAmount = c(0, 150, 10, 300, 220, 0)[seq_len(n)],
              V_Yield = c(NA, "0", "0", "0", "0", "0")[seq_len(n)], MktCoupons = 1)
  if (dup) d$MktID[2] <- d$MktID[1]
  if (bad_prefix) d$MktID[3] <- sprintf("%06d%06d", 199901, 3)
  if (second_month) { d$RpMonth[4] <- m + 1L; d$MktID[4] <- sprintf("%06d%06d", ym + 1, 4) }
  d
}

# A01 DB1B acquisition: download, register, cache, provenance, zip removed
p <- new_project()
zip_csv(db1b_df(2011, 1), "Origin_and_Destination_Survey_DB1BMarket_2011_1.zip")
f <- mirror_fetch()
ok <- acquire_db1b_period(2011, 1, fetch = f, wait = 0)
reg <- read_register(); pv <- read_prov(DB1B_PROV_FILE); cache <- read_cache("data/interim/db1b_pr_2011_Q1.parquet")
check("A01", "DB1B: downloaded, registered (script), PR-only cache, provenance with register id",
      ok && nrow(reg) == 1 && reg$retrieved_at_basis == "script" && nrow(cache) == 4 &&
        all(cache$OriginState == "PR" | cache$DestState == "PR") && pv$register_id == reg$register_id &&
        pv$fare_col == "MktFare" && !file_exists("data/raw/db1b/DB1BMarket_2011_Q1.zip"),
      glue("pr rows {nrow(cache)}; register {nrow(reg)}"))

# A02 Rerun reuses validated cache: no fetch, no new register row
f2 <- mirror_fetch(); ok2 <- acquire_db1b_period(2011, 1, fetch = f2, wait = 0)
check("A02", "DB1B: rerun reuses validated cache (no download, register unchanged)",
      ok2 && attr(f2, "counter")$n == 0 && nrow(read_register()) == 1)

# A12 Tampered cache rebuilt
saveRDS(head(cache, 1), "data/interim/db1b_pr_2011_Q1.parquet")
f3 <- mirror_fetch(); ok3 <- acquire_db1b_period(2011, 1, fetch = f3, wait = 0)
log <- read_csv(ACQ_LOG_FILE, col_types = cols(.default = "c"))
check("A12", "DB1B: tampered cache rejected, re-acquired and logged",
      ok3 && attr(f3, "counter")$n == 1 && any(log$status == "WARN cache rejected") &&
        nrow(read_cache("data/interim/db1b_pr_2011_Q1.parquet")) == 4)
done_project(p)

# A03 Failed download logged, next period still processed, no register row for the failure
p <- new_project()
zip_csv(db1b_df(2011, 3), "Origin_and_Destination_Survey_DB1BMarket_2011_3.zip")
f <- mirror_fetch()
a <- acquire_db1b_period(2011, 2, fetch = f, wait = 0, attempts = 2)   # not in mirror
b <- acquire_db1b_period(2011, 3, fetch = f, wait = 0)
log <- read_csv(ACQ_LOG_FILE, col_types = cols(.default = "c")); reg <- read_register()
check("A03", "DB1B: failed period logged as FAILED; next period continues; no register row",
      !a && b && any(log$period == "2011Q2" & log$status == "FAILED acquisition") &&
        nrow(reg) == 1 && reg$period == "2011Q3")
done_project(p)

# A04 Period mismatch and A05 schema failure: no cache written, zip kept for inspection
p <- new_project()
zip_csv(db1b_df(2012, 1, year_override = 2011), "Origin_and_Destination_Survey_DB1BMarket_2012_1.zip")
zip_csv(db1b_df(2012, 2, drop = "BulkFare"), "Origin_and_Destination_Survey_DB1BMarket_2012_2.zip")
f <- mirror_fetch()
a <- acquire_db1b_period(2012, 1, fetch = f, wait = 0); b <- acquire_db1b_period(2012, 2, fetch = f, wait = 0)
log <- read_csv(ACQ_LOG_FILE, col_types = cols(.default = "c"))
check("A04", "DB1B: rows outside the manifest quarter -> FAILED period mismatch, no cache",
      !a && any(log$status == "FAILED period mismatch") && !file_exists("data/interim/db1b_pr_2012_Q1.parquet"))
check("A05", "DB1B: missing required column -> FAILED schema, no cache",
      !b && any(log$status == "FAILED schema" & grepl("BulkFare", log$detail)) &&
        !file_exists("data/interim/db1b_pr_2012_Q2.parquet"))
done_project(p)

# A06 Unregistered DB1C zip refused
p <- new_project()
z <- zip_csv(db1c_df(202510), "DB1C.MARKET.202510.05NOV2026.csv.zip", dir = "data/raw/db1c")
ok <- cache_db1c_file(z)
log <- read_csv(ACQ_LOG_FILE, col_types = cols(.default = "c"))
check("A06", "DB1C: unregistered zip refused (chain of custody)",
      !ok && any(log$status == "FAILED custody" & log$detail == "unregistered") &&
        !file_exists("data/interim/db1c_pr_202510.parquet"))

# A07 Registered DB1C: validated, geographic filter only, both period fields, zip kept
register_manual(z, "DB1C", "202510")
ok <- cache_db1c_file(z, chunk_size = 2)       # small chunks exercise the streaming path
cache <- read_cache("data/interim/db1c_pr_202510.parquet"); pv <- read_prov(DB1C_PROV_FILE)
check("A07", "DB1C: validated; PR rows kept incl. blank V_Yield and $0 fares; both period fields; zip kept",
      ok && nrow(cache) == 4 && any(is.na(cache$V_Yield)) && any(cache$MktAmount == 0) &&
        all(c("RpYear", "RpMonth", "SchFlYear", "SchFlMonth", "SchFlQuarter") %in% names(cache)) &&
        file_exists(z) && pv$mktid_duplicates == "0" && pv$mktid_prefix_mismatches == "0" &&
        grepl("<blank>=1", pv$v_yield_raw_counts) && pv$reporting_months == "202510",
      pv$v_yield_raw_counts)

# A13 DB1C rerun reuses cache
ok <- cache_db1c_file(z); log <- read_csv(ACQ_LOG_FILE, col_types = cols(.default = "c"))
check("A13", "DB1C: rerun reuses validated cache", ok && tail(log$status, 1) == "cached, validated")
done_project(p)

# A08-A10 DB1C source validation failures: no cache
p <- new_project()
cases <- list(A08 = list(ym = 202511, args = list(dup = TRUE), what = "mktid_unique"),
              A09 = list(ym = 202512, args = list(bad_prefix = TRUE), what = "mktid_prefix_matches"),
              A10 = list(ym = 202601, args = list(second_month = TRUE), what = "one_reporting_month"))
labels <- c(A08 = "DB1C: duplicate MktID -> FAILED source validation, no cache",
            A09 = "DB1C: MktID prefix not equal to RpYear/RpMonth -> FAILED, no cache",
            A10 = "DB1C: two reporting months in one file -> FAILED, no cache")
for (id in names(cases)) {
  cs <- cases[[id]]
  z <- zip_csv(do.call(db1c_df, c(list(cs$ym), cs$args)),
               glue("DB1C.MARKET.{cs$ym}.05NOV2026.csv.zip"), dir = "data/raw/db1c")
  register_manual(z, "DB1C", as.character(cs$ym))
  ok <- cache_db1c_file(z, chunk_size = 3)
  log <- read_csv(ACQ_LOG_FILE, col_types = cols(.default = "c"))
  lr <- log[log$period == as.character(cs$ym), ]
  check(id, labels[[id]], !ok && any(lr$status == "FAILED source validation" & grepl(cs$what, lr$detail)) &&
          !file_exists(glue("data/interim/db1c_pr_{cs$ym}.parquet")), tail(lr$detail, 1))
}
done_project(p)

# A11 CPI: registered with basis script; same-day rerun reuses without a request
p <- new_project()
writeLines(c("series_id\tyear\tperiod\tvalue\tfootnote_codes",
             "CUUR0000SA0\t2025\tM01\t317.671\t", "CUUR0000SA0\t2025\tM02\t319.082\t"), "mirror/cu.data.1.AllItems")
f <- mirror_fetch()
a <- acquire_cpi(fetch = f, date = as.Date("2026-12-11"))
b <- acquire_cpi(fetch = f, date = as.Date("2026-12-11"))
reg <- read_register()
check("A11", "CPI: one request, registered as script; rerun reuses (no second request)",
      a && b && attr(f, "counter")$n == 1 && nrow(reg) == 1 && reg$source == "CPI" &&
        reg$retrieved_at_basis == "script")
done_project(p)

# A14 CPI without contact: refused before any request
p <- new_project()
a <- acquire_cpi(contact = "")
check("A14", "CPI: no PGH_BLS_CONTACT -> FAILED before any request", !a && nrow(read_register()) == 0)
done_project(p)

out <- bind_rows(results)
print(as.data.frame(out), right = FALSE)
dir_create("tests/phase0b")
write_csv(out, "tests/phase0b/last_acquisition_results.csv")
cat(sprintf("\n%d/%d PASS\n", sum(out$result == "PASS"), nrow(out)))
if (any(out$result != "PASS")) quit(status = 1)
