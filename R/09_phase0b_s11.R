# =============================================================================
# PGH · Phase 0B S11 — readiness gate (evidence verification only)
# -----------------------------------------------------------------------------
#   Rscript tests/phase0b/run_s11_tests.R                  # first: expect all PASS
#   Rscript R/09_phase0b_s11.R gate                        # REAL EVIDENCE: only with explicit owner authorization
#   Rscript R/09_phase0b_s11.R release-check <file> [...]  # C49 release filter
#
# Reads committed records, archived evidence, approval files and the outputs
# needed to re-verify approval fingerprints. Reads no raw data, recomputes no
# frozen result, and never chooses the Phase 0B outcome (owner decision, C47).
# Writes and invalidates only outputs/phase0b/s11_* (C50). Exit status 1 on a
# blocking verification failure. Run from the project root with a clean
# working tree under decisions/ (C42).
# =============================================================================

source("R/functions/provenance.R")
source("R/functions/cpi.R")
source("R/functions/acquire_0b.R")
source("R/functions/s5_checks.R")
source("R/functions/s6_s7.R")
source("R/functions/wquantile.R")
source("R/functions/s9.R")
source("R/functions/s10.R")
source("R/functions/s11.R")
source("R/config_phase0b.R")

args <- commandArgs(trailingOnly = TRUE); cmd <- if (length(args)) args[1] else ""
tryCatch({
  if (cmd == "gate" && length(args) == 1) {
    res <- run_s11(); cat(res$console, sep = "\n"); cat("\n"); if (res$blocking_fail) quit(status = 1)
  } else if (cmd == "release-check" && length(args) >= 2) {
    rf <- s11_release_filter(args[-1]); print(as.data.frame(rf), right = FALSE); if (!all(rf$allowed)) quit(status = 1)
  } else {
    cat("Usage: Rscript R/09_phase0b_s11.R gate\n       Rscript R/09_phase0b_s11.R release-check <file> [<file> ...]\n"); quit(status = 2)
  }
}, error = function(err) { cat("S11 stopped (decimal numbers redacted):", redact_numbers(conditionMessage(err)), "\n"); quit(status = 1) })
