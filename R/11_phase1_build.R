# =============================================================================
# PGH · Phase 1 — analytical foundation build
# -----------------------------------------------------------------------------
#   Rscript tests/phase1/run_p1_tests.R                      # first: expect all PASS
#   Rscript R/11_phase1_build.R build [--verify-raw-zips]    # REAL DATA: only with explicit owner authorization
#
# Builds the Phase 1 harmonized datasets (data/processed/p1_*, not in Git) and
# writes checks, report, manifest and measure dictionary (outputs/phase1/p1_*).
# CPI method and floor from S9 approvals 1 and 2 only. Measures only: no H0-H4
# statement. DB1C fares only in *_db1c_restricted files (R2). Exit status 1 on
# a blocking failure (fail-closed: no datasets).
# =============================================================================

source("R/functions/provenance.R")
source("R/functions/cpi.R")
source("R/functions/acquire_0b.R")
source("R/functions/s5_checks.R")
source("R/functions/s6_s7.R")
source("R/functions/wquantile.R")
source("R/functions/s9.R")
source("R/functions/s10.R")
source("R/functions/tails.R")
source("R/functions/p1_measures.R")
source("R/config_phase0b.R")

args <- commandArgs(trailingOnly = TRUE)
vz <- "--verify-raw-zips" %in% args; args <- setdiff(args, "--verify-raw-zips"); cmd <- if (length(args)) args[1] else ""
tryCatch({
  if (cmd == "build" && length(args) == 1) {
    res <- run_p1_build(verify_raw_zips = vz); cat(res$console, sep = "\n"); cat("\n"); if (res$blocking_fail) quit(status = 1)
  } else { cat("Usage: Rscript R/11_phase1_build.R build [--verify-raw-zips]\n"); quit(status = 2) }
}, error = function(err) { cat("Phase 1 build stopped (decimal numbers redacted):", redact_numbers(conditionMessage(err)), "\n"); quit(status = 1) })
