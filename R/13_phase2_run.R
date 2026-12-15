# =============================================================================
# PGH · Phase 2 — runner (P2-2 implementation; preregistration revision 4,
# frozen at commit 8f5c3b3: decisions/2026-12-12_phase2_plan_and_preregistration.md)
# -----------------------------------------------------------------------------
#   Rscript tests/phase2/run_p2_tests.R            # synthetic tests: expect all PASS
#   Rscript tests/phase2/run_p2_mutations.R        # mutation check: expect all DETECTED
#
#   REAL DATA — each only with its own explicit owner authorization (§11):
#   Rscript R/13_phase2_run.R stage-a --confirm-owner-authorized
#       P2-4a: structural outputs only (integrity, Q6 flags and coverage, segments,
#       window coverage, structural minimum evidence, F3/A5/no-service flags)
#       -> outputs/phase2/stage_a/. No window statistic, change or outcome.
#   Rscript R/13_phase2_run.R stage-b <run> --confirm-owner-authorized
#       P2-4b: all assessments, lenses, outcomes; exploratory in separate p2x_ files
#       -> outputs/phase2/stage_b/<run>/. Run twice (e.g. B1, B2) for G7.
#   Rscript R/13_phase2_run.R repro <dirA> <dirB>
#       G7: both manifests list the same files with the same rows and md5.
#
# Reads only the 11 eligible files in data/processed (manifest-checked); never
# reads *_restricted files; never writes to data/ or decisions/. outputs/phase2/
# is gitignored. Exit status 1 on any integrity or blocking failure.
# =============================================================================

source("R/functions/p2_tests.R")
redact <- function(x) gsub("-?[0-9]+\\.[0-9]+", "<number redacted>", x, perl = TRUE)
args <- commandArgs(trailingOnly = TRUE)
ok_flag <- "--confirm-owner-authorized" %in% args; args <- setdiff(args, "--confirm-owner-authorized")
cmd <- if (length(args)) args[1] else ""
usage <- function() { cat("Usage:\n  Rscript R/13_phase2_run.R stage-a --confirm-owner-authorized\n  Rscript R/13_phase2_run.R stage-b <run> --confirm-owner-authorized\n  Rscript R/13_phase2_run.R repro <dirA> <dirB>\n"); quit(status = 2) }
summarise_integrity <- function(r) cat(sprintf("Integrity: %d/%d PASS%s\n", sum(r$result == "PASS"), nrow(r),
                                               if (any(r$result != "PASS")) paste0(" — FAIL: ", paste(r$id[r$result != "PASS"], collapse = ", ")) else ""))
tryCatch({
  if (cmd %in% c("stage-a", "stage-b") && !ok_flag) { cat("Refused: real-data stages need --confirm-owner-authorized (preregistration §11).\n"); quit(status = 2) }
  if (cmd == "stage-a" && length(args) == 1) {
    res <- p2_stage_a(".", "outputs/phase2/stage_a"); summarise_integrity(res$integrity)
    if (res$blocking_fail) { cat("Stage A stopped (fail-closed): only p2a_integrity.csv written.\n"); quit(status = 1) }
    cat(sprintf("Stage A complete: %d structural files in outputs/phase2/stage_a (no statistics, no outcomes).\n", length(res$outputs)))
  } else if (cmd == "stage-b" && length(args) == 2) {
    out <- path("outputs/phase2/stage_b", args[2]); if (dir_exists(out)) { cat("Refused: ", out, " exists; use a new run name.\n", sep = ""); quit(status = 2) }
    res <- p2_stage_b(".", out); summarise_integrity(res$integrity)
    if (res$blocking_fail) { cat("Stage B stopped (fail-closed): only p2b_integrity.csv written.\n"); quit(status = 1) }
    cat(sprintf("Stage B complete: outputs in %s (%d assessment rows, %d outcomes; exploratory in p2x_ files).\n", out, nrow(res$outputs$p2b_assessments), nrow(res$outputs$p2b_outcomes)))
  } else if (cmd == "repro" && length(args) == 3) {
    r <- p2_repro(args[2], args[3]); cat(sprintf("G7 repro: %s (%d files compared)\n", if (r$ok) "PASS" else "FAIL", r$files)); if (!r$ok) quit(status = 1)
  } else usage()
}, error = function(err) { cat("Phase 2 run stopped (decimal numbers redacted):", redact(conditionMessage(err)), "\n"); quit(status = 1) })
