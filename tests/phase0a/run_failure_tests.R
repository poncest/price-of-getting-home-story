# =============================================================================
# PGH · Phase 0A failure-path tests
# Run from the project root:   Rscript tests/phase0a/run_failure_tests.R
#
# Each scenario builds a synthetic fixture in a temp folder, runs
# R/00_phase0a_spike.R there OFFLINE (download.file is disabled), and checks
# that the gate reaches the expected verdict. Success AND failure paths.
# Nothing touches the real data/ or outputs/ folders.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble) })
source("tests/phase0a/make_fixture.R")

SCRIPT    <- normalizePath("R/00_phase0a_spike.R")
HAS_ARROW <- requireNamespace("arrow", quietly = TRUE)

# Offline prelude; parquet falls back to RDS only where arrow is not installed.
prelude <- path(tempdir(), "pgh_prelude.R")
writeLines(c(
  '# Offline by default. With PGH_TEST_MIRROR set, serves files from that folder:',
  '# the first request per file returns a truncated copy plus a warning (like a timeout).',
  'download.file <- function(url, destfile, ...) {',
  '  m <- Sys.getenv("PGH_TEST_MIRROR")',
  '  if (m == "") stop("offline test: network disabled")',
  '  src <- file.path(m, basename(url))',
  '  if (!file.exists(src)) stop("offline test: not in mirror")',
  '  cnt <- paste0(src, ".count")',
  '  n <- if (file.exists(cnt)) as.integer(readLines(cnt)) else 0L',
  '  writeLines(as.character(n + 1L), cnt)',
  '  if (n == 0L) {',
  '    con <- file(src, "rb"); b <- readBin(con, "raw", file.size(src) %/% 3); close(con)',
  '    writeBin(b, destfile)',
  '    warning("downloaded length != reported length (simulated timeout)")',
  '  } else file.copy(src, destfile, overwrite = TRUE)',
  '  invisible(0L)',
  '}',
  if (!HAS_ARROW) c('write_parquet <- function(x, p) saveRDS(x, p)',
                    'read_parquet  <- function(p) readRDS(p)')), prelude)
script_copy <- path(tempdir(), "pgh_spike_under_test.R")
src <- readLines(SCRIPT)
if (!HAS_ARROW) src <- sub("^\\s*library\\(arrow\\)\\s*$", "  NULL", src)
writeLines(src, script_copy)

run_spike <- function(root, mirror = "") {
  log <- path(root, "run.log")
  status <- system2("Rscript", c("-e", shQuote(glue::glue(
    'setwd("{root}"); source("{prelude}"); source("{script_copy}")'))),
    stdout = log, stderr = log, env = paste0("PGH_TEST_MIRROR=", mirror))
  gate <- path(root, "outputs/phase0/gate_assessment.md")
  verdict <- if (file_exists(gate)) {
    v <- grep("Technical feasibility verdict:", readLines(gate), value = TRUE)
    sub(".*verdict: ", "", v[1])
  } else "NO GATE FILE"
  list(exit = status, verdict = verdict, out = path(root, "outputs/phase0"))
}
read_out <- function(r, f) read_csv(path(r$out, f), show_col_types = FALSE)
new_root <- function(name) { p <- path(tempdir(), "pgh_tests", name); if (dir_exists(p)) dir_delete(p); dir_create(p) }
save_cache <- function(x, p) if (HAS_ARROW) arrow::write_parquet(x, p) else saveRDS(x, p)
load_cache <- function(p) if (HAS_ARROW) arrow::read_parquet(p) else readRDS(p)

results <- list()
record <- function(id, scenario, expected, actual, ok, detail = "") {
  results[[length(results) + 1]] <<- tibble(id, scenario, expected, actual,
                                            result = if (isTRUE(ok)) "PASS" else "FAIL", detail)
  cat(sprintf("[%s] %s %s -> %s %s\n", if (isTRUE(ok)) "PASS" else "FAIL", id, scenario, actual, detail))
}

# T01 Complete valid dataset -> GO (+ cargo/charter exclusion, airport set) --
r <- run_spike(make_fixture(new_root("t01")))
disc <- read_out(r, "airport_discovery.csv")
qual <- sort(unique(disc$airport[disc$qualifies]))
cargo_excluded <- any(disc$airport == "SJU" & grepl("all-cargo \\(excluded\\)", disc$service))
charter_excluded <- any(disc$airport == "BQN" & grepl("charter \\(excluded\\)", disc$service))
record("T01", "Complete valid dataset", "GO to 0B", r$verdict,
       r$verdict == "GO to 0B" && identical(qual, c("BQN", "PSE", "SJU")) && cargo_excluded && charter_excluded,
       glue::glue("qualifying={paste(qual, collapse=',')}; cargo excluded={cargo_excluded}; charter excluded={charter_excluded}"))

# T10 Complete source month with no qualifying service -> zero service ------
acc <- read_out(r, "access_coverage.csv")
z <- acc$status[acc$pr_airport == "PSE" & acc$YEAR == 2019 & acc$MONTH == 10]
record("T10", "Complete month, no qualifying service", "zero service", z, identical(z, "zero service"))
not_rel <- unique(acc$status[acc$YEAR == 2026 & acc$MONTH == 12])
record("T10b", "Month after expected latest release", "not yet released", not_rel,
       identical(not_rel, "not yet released"))

# T02 Non-SJU airport below threshold -> CONDITIONAL GO ---------------------
r <- run_spike(make_fixture(new_root("t02"), db1b_edit = function(d, y, q) {
  if (y == 2024 && q == 2) {
    pse <- which(d$Dest == "PSE" | d$Origin == "PSE")
    d <- d[-pse[-(1:15)], ]
  }
  d
}))
record("T02", "PSE below sample threshold in 2024Q2", "CONDITIONAL GO to 0B", r$verdict,
       r$verdict == "CONDITIONAL GO to 0B")

# T03 Entire SJU quarter missing -> NOT READY -------------------------------
r <- run_spike(make_fixture(new_root("t03"), db1b_edit = function(d, y, q) {
  if (y == 2025 && q == 2) d <- filter(d, Dest != "SJU", Origin != "SJU")
  d
}))
fc <- read_out(r, "fare_coverage.csv")
s <- fc$status[fc$pr_airport == "SJU" & fc$period_q == "2025Q2" & fc$direction == "inbound"]
record("T03", "SJU has no records in 2025Q2", "NOT READY", r$verdict,
       r$verdict == "NOT READY" && identical(s, "no eligible fare observations"),
       glue::glue("SJU 2025Q2 status: {s}"))

# T04 DB1C month missing -> NOT READY ---------------------------------------
r <- run_spike(make_fixture(new_root("t04"), db1c_months = c(7, 9)))
fc <- read_out(r, "fare_coverage.csv")
s <- unique(fc$status[fc$period_q == "2025Q3"])
record("T04", "DB1C August 2025 missing", "NOT READY", r$verdict,
       r$verdict == "NOT READY" && identical(s, "missing source data"),
       glue::glue("2025Q3 status: {paste(s, collapse=',')}"))

# T05 Duplicate source file -> NOT READY ------------------------------------
root <- make_fixture(new_root("t05"))
file_copy(path(root, "data/raw/db1c/DB1C_2025_07.zip"), path(root, "data/raw/db1c/DB1C_2025_07 (1).zip"))
r <- run_spike(root)
ic <- read_out(r, "integrity_checks.csv")
record("T05", "Same DB1C month downloaded twice", "NOT READY", r$verdict,
       r$verdict == "NOT READY" && any(ic$status == "FAIL" & grepl("202507", ic$check)),
       paste(ic$check[ic$status == "FAIL"], collapse = "; "))

# T06 Cached parquet with incorrect schema -> NOT READY ---------------------
root <- make_fixture(new_root("t06"))
r1 <- run_spike(root)
cache <- path(root, "data/interim/db1b_pr_2024_Q3.parquet")
save_cache(select(load_cache(cache), -BulkFare), cache)
r <- run_spike(root)
mf <- read_out(r, "acquisition_manifest.csv")
st <- mf$status[mf$source == "DB1B" & mf$period == "2024Q3"]
record("T06", "Corrupted cache (column dropped) after a GO run", "NOT READY", r$verdict,
       r1$verdict == "GO to 0B" && r$verdict == "NOT READY" && grepl("cache rejected", st),
       glue::glue("first run {r1$verdict}; manifest: {st}"))

# T07 Negative passenger weights -> excluded and reported -------------------
r <- run_spike(make_fixture(new_root("t07"), db1b_edit = function(d, y, q) {
  # only in-scope rows (mainland origin -> SJU), so the geography screen can't absorb them
  if (y == 2024 && q == 3) d$Passengers[d$Dest == "SJU" & d$OriginState %in% c(state.abb, "DC")][1:40] <- -1L
  d
}))
fx <- read_out(r, "fare_exclusions.csv")
bad <- fx$invalid_weight_rows[fx$era == "DB1B" & grepl("^2 valid passenger", fx$step)]
record("T07", "Negative passenger weights in 2024Q3", "excluded + reported; GO to 0B",
       glue::glue("{r$verdict}; {bad} invalid-weight rows"),
       r$verdict == "GO to 0B" && isTRUE(bad >= 40))

# T08 Incomplete CPI quarter -> NOT READY -----------------------------------
r <- run_spike(make_fixture(new_root("t08"), cpi_end = as.Date("2025-08-01")))
fc <- read_out(r, "fare_coverage.csv")
rf <- unique(fc$real_fare_status[fc$period_q == "2025Q3" & fc$status == "supported"])
record("T08", "CPI ends Aug 2025 (2025Q3 has 2 of 3 months)", "NOT READY", r$verdict,
       r$verdict == "NOT READY" && identical(rf, "not computed: CPI quarter incomplete"),
       glue::glue("2025Q3 real fares: {paste(rf, collapse=',')}"))

# T09 Missing T-100 source month -> missing, not zero -----------------------
r <- run_spike(make_fixture(new_root("t09"), t100_edit = function(d, y) {
  if (y == 2019) d <- filter(d, month != 6)
  d
}))
acc <- read_out(r, "access_coverage.csv")
s <- unique(acc$status[acc$YEAR == 2019 & acc$MONTH == 6])
record("T09", "T-100 June 2019 absent from source", "NOT READY; 'missing in source'",
       glue::glue("{r$verdict}; {paste(s, collapse=',')}"),
       r$verdict == "NOT READY" && identical(s, "missing in source"))

# T12 Partial T-100 month -> NOT READY --------------------------------------
r <- run_spike(make_fixture(new_root("t12"), t100_edit = function(d, y) {
  if (y == 2024) d <- filter(d, !(month == 3 & row_number() %% 4 != 0))
  d
}))
acc <- read_out(r, "access_coverage.csv")
s <- unique(acc$status[acc$YEAR == 2024 & acc$MONTH == 3])
record("T12", "T-100 March 2024 only partly downloaded", "NOT READY; 'partial'",
       glue::glue("{r$verdict}; {paste(s, collapse=',')}"),
       r$verdict == "NOT READY" && grepl("partial", s))

# T11 Failed rerun after a successful run -> previous GO must not survive ---
root <- make_fixture(new_root("t11"))
r1 <- run_spike(root)
file_delete(dir_ls(path(root, "data/raw/t100")))
r <- run_spike(root)
leftover_csv <- length(dir_ls(r$out, glob = "*fare_coverage.csv"))
record("T11", "Rerun fails after a GO run (T-100 removed)", "NOT READY (run stopped); no stale outputs",
       glue::glue("first {r1$verdict}; second {r$verdict}; stale fare_coverage files={leftover_csv}"),
       r1$verdict == "GO to 0B" && grepl("NOT READY", r$verdict) && leftover_csv == 0)

# T13 Corrupted cache that is successfully re-acquired -> GO, G2 PASS -------
# Regression test: a rejected-but-repaired cache must not fail the schema gate.
root <- make_fixture(new_root("t13"))
r1 <- run_spike(root)
cache <- path(root, "data/interim/db1b_pr_2024_Q3.parquet")
save_cache(select(load_cache(cache), -BulkFare), cache)
# Put the source zip back so re-acquisition succeeds offline.
fresh <- make_fixture(new_root("t13_src"))
file_copy(path(fresh, "data/raw/db1b/DB1BMarket_2024_Q3.zip"),
          path(root, "data/raw/db1b/DB1BMarket_2024_Q3.zip"), overwrite = TRUE)
r <- run_spike(root)
gate <- readLines(path(r$out, "gate_assessment.md"))
g2 <- sub("^\\| G2 Schema \\| (\\w+) .*", "\\1", grep("^\\| G2 Schema", gate, value = TRUE))
ic <- read_out(r, "integrity_checks.csv")
warned <- any(ic$status == "WARN" & grepl("2024Q3 cache rejected", ic$check))
record("T13", "Corrupted cache, source zip available (recovery)", "GO to 0B; G2 PASS; cache WARN",
       glue::glue("{r$verdict}; G2 {g2}; cache warning logged={warned}"),
       r1$verdict == "GO to 0B" && r$verdict == "GO to 0B" && identical(g2, "PASS") && warned)

# T14 DB1C with the record-description spellings still parses -------------
r <- run_spike(make_fixture(new_root("t14"), db1c_doc_names = TRUE))
record("T14", "DB1C files using documented column spellings", "GO to 0B", r$verdict,
       r$verdict == "GO to 0B")

# T15 Provisional DB1C screen is labeled and the documented rule is preserved
r <- run_spike(make_fixture(new_root("t15")))
sens <- read_out(r, "db1c_validity_sensitivity.csv")
fc   <- read_out(r, "fare_coverage.csv")
doc_pax  <- sum(sens$passengers[sens$view == "documented_v1"], na.rm = TRUE)
prov_pax <- sum(sens$passengers[sens$view == "provisional_v0"], na.rm = TRUE)
blank_seen <- any(sens$v_yield == "<blank>", na.rm = TRUE)
labeled <- all(grepl("PROVISIONAL", fc$validity_rule[fc$era == "DB1C"]))
gate <- readLines(path(r$out, "gate_assessment.md"))
g10 <- any(grepl("^\\| G10 DB1C fare validity \\| UNRESOLVED", gate))
record("T15", "Provisional V_Yield screen labeled; documented rule kept", "documented=0 pax; provisional>0; G10 UNRESOLVED",
       glue::glue("documented {doc_pax} pax; provisional {prov_pax} pax; blanks seen={blank_seen}; labeled={labeled}; G10={g10}"),
       doc_pax == 0 && prov_pax > 0 && blank_seen && labeled && g10)

# T16 Truncated DB1B zip left by an interrupted download, offline -> clean NOT READY
root <- make_fixture(new_root("t16"))
z <- path(root, "data/raw/db1b/DB1BMarket_2024_Q3.zip")
writeBin(readBin(z, "raw", as.numeric(file_size(z)) %/% 4), z)               # simulate a cut-off download
r <- run_spike(root)
mf <- read_out(r, "acquisition_manifest.csv")
st <- mf$status[mf$source == "DB1B" & mf$period == "2024Q3"]
record("T16", "Truncated DB1B zip on disk, re-download impossible", "NOT READY; zip removed; no crash",
       glue::glue("{r$verdict}; manifest: {st}; zip still present={file_exists(z)}"),
       r$verdict == "NOT READY" && grepl("FAILED download", st) && !file_exists(z))

# T17 Truncated zip on disk + first download attempt times out + retry succeeds -> GO
root <- make_fixture(new_root("t17"))
mirror <- dir_create(path(tempdir(), "pgh_tests", "t17_mirror"))
file_copy(path(root, "data/raw/db1b/DB1BMarket_2024_Q3.zip"),
          path(mirror, "Origin_and_Destination_Survey_DB1BMarket_2024_3.zip"), overwrite = TRUE)
z <- path(root, "data/raw/db1b/DB1BMarket_2024_Q3.zip")
writeBin(readBin(z, "raw", as.numeric(file_size(z)) %/% 4), z)
r <- run_spike(root, mirror = mirror)
ic <- read_out(r, "integrity_checks.csv")
removed <- any(ic$status == "WARN" & grepl("2024Q3 incomplete zip removed", ic$check))
attempts <- as.integer(readLines(path(mirror, "Origin_and_Destination_Survey_DB1BMarket_2024_3.zip.count")))
record("T17", "Truncated zip removed; timeout on attempt 1, retry succeeds", "GO to 0B; 2 attempts; WARN logged",
       glue::glue("{r$verdict}; attempts={attempts}; removal logged={removed}"),
       r$verdict == "GO to 0B" && attempts == 2 && removed)

# ---- Summary ------------------------------------------------------------------
res <- bind_rows(results)
write_csv(res, "tests/phase0a/last_results.csv")
cat(sprintf("\n%d of %d checks passed (arrow %s).\n", sum(res$result == "PASS"), nrow(res),
            if (HAS_ARROW) "installed: real parquet" else "missing: RDS stand-in"))
if (any(res$result == "FAIL")) quit(status = 1)
