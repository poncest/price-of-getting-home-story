# =============================================================================
# PGH · Phase 0B S6 + S7
# -----------------------------------------------------------------------------
#   Rscript tests/phase0b/run_s6_s7_tests.R     # first: expect all PASS
#   Rscript R/05_phase0b_s6_s7.R                      # raw DB1C zip custody inherited from S5 (C9)
#   Rscript R/05_phase0b_s6_s7.R --verify-raw-zips    # also re-hash the 14 DB1C zips (~4.4 GB)
#
# S6 applies the approved D3 rule (DB1C reporting quarter; 2026Q3 = incomplete
#    quarter). S7 runs only if every S6 blocking check passes.
# S7 discovers PR airports from the full T-100 history, builds the expected
#    airport-quarter grid and gives every cell one of the four fare-cell
#    statuses. PROVISIONAL: recomputed after D4 selects the primary floor (C6).
#
# Read-only over registered data. Writes outputs/phase0b/s6_*.csv, s7_*.csv,
# s6_s7_checks.csv and s6_s7_report.md. Computes no fare statistic.
# Exit status 1 if any blocking check fails.
# =============================================================================

source("R/functions/provenance.R")
source("R/functions/acquire_0b.R")
source("R/functions/s5_checks.R")
source("R/functions/s6_s7.R")
source("R/config_phase0b.R")

res <- run_s6_s7(verify_raw_zips = "--verify-raw-zips" %in% commandArgs(trailingOnly = TRUE))
print(as.data.frame(dplyr::select(res$checks, id, status, check)), right = FALSE)
cat("\n", res$verdict, "\n", sep = "")
if (res$blocking_fail) quit(status = 1)
