# =============================================================================
# PGH · Phase 0B S9 — CPI and fare-floor sensitivities (D7 -> D4 -> C6)
# -----------------------------------------------------------------------------
#   Rscript tests/phase0b/run_s9_tests.R                           # first: expect all PASS
#   Rscript R/07_phase0b_s9.R d7        [--verify-raw-zips]        # stage A
#   Rscript R/07_phase0b_s9.R approve d7 <linear|geometric> <decision record .md>   # OWNER only
#   Rscript R/07_phase0b_s9.R d4        [--verify-raw-zips]        # stage B (needs a valid D7 approval)
#   Rscript R/07_phase0b_s9.R approve d4 <nominal25|a1> <decision record .md>       # OWNER only
#   Rscript R/07_phase0b_s9.R recompute [--verify-raw-zips]        # stage C (needs valid D7 + D4 approvals)
#
# The CPI method and the floor come ONLY from the approvals file
# (decisions/evidence/s9_stage_approvals.csv), never from the command line (C24).
# An approval must equal the preregistered rule outcome, or it is refused.
# Re-running a stage invalidates its own and all downstream working outputs.
# Read-only over registered data. Exit status 1 on a blocking failure (fail-closed).
# =============================================================================

source("R/functions/provenance.R")
source("R/functions/cpi.R")
source("R/functions/acquire_0b.R")
source("R/functions/s5_checks.R")
source("R/functions/s6_s7.R")
source("R/functions/wquantile.R")
source("R/functions/s9.R")
source("R/config_phase0b.R")

args <- commandArgs(trailingOnly = TRUE)
vz <- "--verify-raw-zips" %in% args; args <- setdiff(args, "--verify-raw-zips")
cmd <- if (length(args)) args[1] else ""
show <- function(res) {
  print(as.data.frame(dplyr::select(res$checks, id, status, check)), right = FALSE)
  cat("\n", res$verdict, "\n", sep = ""); if (res$blocking_fail) quit(status = 1)
}
if (cmd == "d7") show(run_s9a(verify_raw_zips = vz)) else
if (cmd == "d4") show(run_s9b(verify_raw_zips = vz)) else
if (cmd == "recompute") show(run_s9c(verify_raw_zips = vz)) else
if (cmd == "approve" && length(args) == 4) {
  r <- approve_stage(args[2], args[3], args[4]); cat(r$msg, "\n"); if (!r$ok) quit(status = 1)
} else {
  cat("Usage: Rscript R/07_phase0b_s9.R d7 | d4 | recompute [--verify-raw-zips]\n",
      "       Rscript R/07_phase0b_s9.R approve <d7|d4> <decision> <decision record .md>\n"); quit(status = 2)
}
