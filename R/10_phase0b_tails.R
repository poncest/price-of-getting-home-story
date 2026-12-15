# =============================================================================
# PGH · Phase 0B AC02 check 5 — tails diagnostic (remediation; diagnostics only)
# -----------------------------------------------------------------------------
#   Rscript tests/phase0b/run_tails_tests.R                   # first: expect all PASS
#   Rscript R/10_phase0b_tails.R run [--verify-raw-zips]      # REAL DATA: only with explicit owner authorization
#
# CPI method and floor from S9 approvals 1 and 2 only. Reads the validated
# caches and registered T-100 files through the frozen S9 loader; applies no
# new exclusion, cap or threshold. Writes and invalidates only
# outputs/phase0b/tails_*; value outputs RESTRICTED (C18, C37). Console shows
# check statuses only; error messages are printed with decimals redacted.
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
source("R/config_phase0b.R")

args <- commandArgs(trailingOnly = TRUE)
vz <- "--verify-raw-zips" %in% args; args <- setdiff(args, "--verify-raw-zips"); cmd <- if (length(args)) args[1] else ""
tryCatch({
  if (cmd == "run" && length(args) == 1) {
    res <- run_tails(verify_raw_zips = vz); cat(res$console, sep = "\n"); cat("\n"); if (res$blocking_fail) quit(status = 1)
  } else { cat("Usage: Rscript R/10_phase0b_tails.R run [--verify-raw-zips]\n"); quit(status = 2) }
}, error = function(err) { cat("Tails diagnostic stopped (decimal numbers redacted):", redact_numbers(conditionMessage(err)), "\n"); quit(status = 1) })
