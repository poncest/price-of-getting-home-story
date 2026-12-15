# =============================================================================
# PGH · Phase 0B S10 — D5 series-break evaluation
# -----------------------------------------------------------------------------
#   Rscript tests/phase0b/run_s10_tests.R                     # first: expect all PASS
#   Rscript R/08_phase0b_s10.R run [--verify-raw-zips]        # REAL DATA: only with explicit owner authorization
#   Rscript R/08_phase0b_s10.R approve <not_contradicted|not_established> <decision record .md>   # OWNER only (approval 3)
#   Rscript R/08_phase0b_s10.R release-check <file> [<file> ...]                                 # C18 / C37 release filter
#
# The CPI method and the fare floor come ONLY from S9 approvals 1 and 2
# (decisions/evidence/s9_stage_approvals.csv, read only). Approval 3 goes to
# decisions/evidence/s10_approval.csv (append-only) and must equal the
# preregistered rule outcome (C35, C38). S10 writes and invalidates only
# outputs/phase0b/s10_* files; it never runs or rewrites an S9 stage (C39).
# Console output carries check ids, statuses and verdict labels only; error
# messages are printed with decimal numbers redacted (C37). Exit status 1 on a
# blocking failure (fail-closed).
# =============================================================================

source("R/functions/provenance.R")
source("R/functions/cpi.R")
source("R/functions/acquire_0b.R")
source("R/functions/s5_checks.R")
source("R/functions/s6_s7.R")
source("R/functions/wquantile.R")
source("R/functions/s9.R")
source("R/functions/s10.R")
source("R/config_phase0b.R")

args <- commandArgs(trailingOnly = TRUE)
vz <- "--verify-raw-zips" %in% args; args <- setdiff(args, "--verify-raw-zips")
cmd <- if (length(args)) args[1] else ""
fail <- function(msg) { cat("S10 stopped (decimal numbers redacted):", redact_numbers(msg), "\n"); quit(status = 1) }

tryCatch({
  if (cmd == "run" && length(args) == 1) {
    res <- run_s10(verify_raw_zips = vz)
    cat(res$console, sep = "\n"); cat("\n")
    if (res$blocking_fail) quit(status = 1)
  } else if (cmd == "approve" && length(args) == 3) {
    r <- approve_s10(args[2], args[3]); cat(r$msg, "\n"); if (!r$ok) quit(status = 1)
  } else if (cmd == "release-check" && length(args) >= 2) {
    rf <- s10_release_filter(args[-1]); print(as.data.frame(rf), right = FALSE)
    if (!all(rf$allowed)) quit(status = 1)
  } else {
    cat("Usage: Rscript R/08_phase0b_s10.R run [--verify-raw-zips]\n",
        "       Rscript R/08_phase0b_s10.R approve <not_contradicted|not_established> <decision record .md>\n",
        "       Rscript R/08_phase0b_s10.R release-check <file> [<file> ...]\n"); quit(status = 2)
  }
}, error = function(err) fail(conditionMessage(err)))
