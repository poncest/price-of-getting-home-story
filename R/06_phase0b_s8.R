# =============================================================================
# PGH · Phase 0B S8 — cross-source reconciliation diagnostic (D6)
# -----------------------------------------------------------------------------
#   Rscript tests/phase0b/run_s8_tests.R          # first: expect all PASS
#   Rscript R/06_phase0b_s8.R                     # raw DB1C zip custody inherited from S5 (C9)
#   Rscript R/06_phase0b_s8.R --verify-raw-zips   # also re-hash the 14 DB1C zips
#
# Read-only over registered data. Writes outputs/phase0b/s8_*.csv and s8_report.md.
# D6 flags are diagnostic: they never change the exit status. Exit status 1 only
# if a custody, completeness or integrity check fails. Reads no fare column.
# Decisions: preregistration D6/C5; decisions/2026-12-11_s8_implementation_decisions.md C10–C14.
# =============================================================================

source("R/functions/provenance.R")
source("R/functions/acquire_0b.R")
source("R/functions/s5_checks.R")
source("R/functions/s6_s7.R")
source("R/functions/s8.R")
source("R/config_phase0b.R")

res <- run_s8(verify_raw_zips = "--verify-raw-zips" %in% commandArgs(trailingOnly = TRUE))
print(as.data.frame(dplyr::select(res$checks, id, status, check)), right = FALSE)
cat("\n", res$verdict, "\n", sep = "")
if (res$blocking_fail) quit(status = 1)
