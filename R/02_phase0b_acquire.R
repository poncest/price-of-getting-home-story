# =============================================================================
# PGH · Phase 0B acquisition (S4 automated batches; DB1C cache for S3 files)
# -----------------------------------------------------------------------------
# Run from the project root:
#
#   Rscript R/02_phase0b_acquire.R cpi              # B0: one BLS pull (needs PGH_BLS_CONTACT)
#   Rscript R/02_phase0b_acquire.R db1b B1          # one or more DB1B batches: B1 B2 B3 B4
#   Rscript R/02_phase0b_acquire.R db1c             # validate + cache every registered DB1C month
#
# Periods come only from the frozen plan
# (decisions/evidence/2026-12-11_phase0b_acquisition_plan.csv) and the frozen
# boundaries (R/config_phase0b.R). Downloads are sequential, one at a time.
# Re-running is safe: validated caches are reused and failed periods retried.
# Every result goes to outputs/phase0b/acquisition_log.csv. A run with any
# failure ends with exit status 1 and lists the failed periods.
# Acquisition only: completeness and integrity checks are S5.
# =============================================================================

source("R/functions/provenance.R")
source("R/functions/cpi.R")
source("R/functions/acquire_0b.R")
source("R/config_phase0b.R")
options(timeout = max(3600, getOption("timeout")))   # DB1B zips are 75–110 MB

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else ""
if (!mode %in% c("cpi", "db1b", "db1c"))
  stop("Usage: Rscript R/02_phase0b_acquire.R cpi | db1b B1 [B2 B3 B4] | db1c", call. = FALSE)

plan <- read_csv("decisions/evidence/2026-12-11_phase0b_acquisition_plan.csv",
                 col_types = cols(.default = "c"), show_col_types = FALSE)
results <- list()
record <- function(source, period, ok) results[[length(results) + 1]] <<- tibble(source, period, ok)

if (mode == "cpi") {
  record("CPI", "2010-01+", acquire_cpi())

} else if (mode == "db1b") {
  batches <- args[-1]
  bad <- setdiff(batches, c("B1", "B2", "B3", "B4"))
  if (!length(batches) || length(bad)) stop("Give one or more of B1 B2 B3 B4", call. = FALSE)
  todo <- plan |> filter(source == "DB1B", batch %in% batches)
  message(glue("DB1B batches {paste(batches, collapse = ' ')}: {nrow(todo)} quarters"))
  for (i in seq_len(nrow(todo))) {
    y <- as.integer(substr(todo$period[i], 1, 4)); q <- as.integer(substr(todo$period[i], 6, 6))
    ok <- tryCatch(acquire_db1b_period(y, q),
                   error = function(e) { acq_log("DB1B", todo$period[i], "FAILED error", conditionMessage(e)); FALSE })
    record("DB1B", todo$period[i], ok)
    if (i < nrow(todo)) Sys.sleep(3)   # pause between requests to BTS
  }

} else if (mode == "db1c") {
  months <- format(seq(as.Date(paste0(DB1C_FIRST_MONTH, "-01")),
                       as.Date(paste0(DB1C_EXPECTED_LATEST, "-01")), by = "month"), "%Y%m")
  zips <- dir_ls("data/raw/db1c", regexp = "^.*/DB1C\\.MARKET\\.[0-9]{6}\\..*\\.csv\\.zip$",
                 recurse = FALSE, fail = FALSE)
  for (m in months) {
    f <- zips[db1c_month_from_name(zips) == as.integer(m)]
    if (length(f) == 0) { acq_log("DB1C", m, "MISSING", "no file in data/raw/db1c"); record("DB1C", m, FALSE); next }
    if (length(f) > 1)  { acq_log("DB1C", m, "FAILED", paste("more than one file:", paste(path_file(f), collapse = "; ")))
                          record("DB1C", m, FALSE); next }
    ok <- tryCatch(cache_db1c_file(f),
                   error = function(e) { acq_log("DB1C", m, "FAILED error", conditionMessage(e)); FALSE })
    record("DB1C", m, ok)
  }
}

res <- bind_rows(results)
cat(sprintf("\n%s: %d of %d periods OK\n", mode, sum(res$ok), nrow(res)))
if (any(!res$ok)) {
  cat("NOT OK (see outputs/phase0b/acquisition_log.csv):", paste(res$period[!res$ok], collapse = ", "), "\n")
  quit(status = 1)
}
