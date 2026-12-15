# =============================================================================
# PGH · Phase 0B S11 mutation check (offline, synthetic data only)
# Run from the project root:   Rscript tests/phase0b/run_s11_mutations.R
# Each mutation copies R/functions/s11.R to a temporary file, applies one
# deliberate defect (every pattern must occur exactly once) and runs
# tests/phase0b/run_s11_tests.R against it (PGH_S11_SRC). Expect every
# mutation detected. The real R/functions/s11.R is never modified.
# =============================================================================

suppressPackageStartupMessages({ library(tibble); library(dplyr); library(readr); library(fs) })
src <- readLines("R/functions/s11.R", warn = FALSE) |> paste(collapse = "\n")
M <- list(
  N01 = list("archive md5 not compared", c("tibble(stage = s$stage, file = as.character(f), ok = !is.na(act) & act == b$md5," = "tibble(stage = s$stage, file = as.character(f), ok = !is.na(act),")),
  N02 = list("stale approval accepted", c("chain <- !is.null(a7) && !is.null(a4) && !is.null(a5) && all(fpm)" = "chain <- TRUE")),
  N03 = list("consistency check dropped", c("TRUE, all(cons)," = "TRUE, TRUE,")),
  N04 = list("V1 shows zeros", c('sampled_pax = if_else(inc, "", sampled_pax)' = 'sampled_pax = if_else(inc, "0", sampled_pax)')),
  N05 = list("V1 drops incomplete rows", c("cells |> mutate(v1_treatment" = "cells |> filter(fare_status != INCOMPLETE_Q) |> mutate(v1_treatment")),
  N06 = list("V1 coverage check disabled", c("c_coverage_unchanged = identical(coverage_from_cells(raw), coverage_from_cells(treated))" = "c_coverage_unchanged = TRUE")),
  N07 = list("empty pointer accepted", c('if (!length(f)) return("no pointer")' = 'if (!length(f)) return("verified")')),
  N08 = list("outcome auto-selected", c("decision = S11_OWNER_DECISION)" = 'decision = "CONDITIONAL GO")')),
  N09 = list("leak scan disabled", c("if (sum(s$hits) > 0) {" = "if (FALSE) {")),
  N10 = list("writes outside s11_*", c('write_csv(S11_REQUIREMENTS, path(out, "s11_phase1_requirements.csv"))' = 'write_csv(S11_REQUIREMENTS, path(out, "s9c_status_changes.csv"))')),
  N11 = list("uncommitted decisions/ ignored", c("all(trk) && !length(dirty) && s5" = "all(trk) && s5")),
  N12 = list("evidence gaps ignored", c('nzchar(gap) ~ "Blocking failure", TRUE ~ class)' = "TRUE ~ class)")),
  N13 = list("eligibility not checked", c("AC01 = list(ok = elig_pass == 7" = "AC01 = list(ok = TRUE")),
  N14 = list("AC02-5 hardcoded satisfied", c("`AC02-5` = tails_evidence_ok())" = "`AC02-5` = list(ok = TRUE, why = \"\"))")),
  N15 = list("tails archive not verified", c(',\n  "Tails", "decisions/evidence/2026-12-11_tails_review.md",   "decisions/evidence/2026-12-11_tails")' = ")")))
res <- list()
for (id in names(M)) {
  s <- src; ok_pat <- TRUE
  for (k in seq_along(M[[id]][[2]])) {
    pat <- names(M[[id]][[2]])[k]; n <- lengths(regmatches(s, gregexpr(pat, s, fixed = TRUE)))
    if (n != 1) { ok_pat <- FALSE; break }
    s <- sub(pat, M[[id]][[2]][[k]], s, fixed = TRUE)
  }
  if (!ok_pat) { res[[id]] <- tibble(id, mutation = M[[id]][[1]], result = "PATTERN NOT FOUND ONCE"); next }
  f <- tempfile(fileext = ".R"); writeLines(s, f)
  st <- system2("Rscript", "tests/phase0b/run_s11_tests.R", env = paste0("PGH_S11_SRC=", f), stdout = FALSE, stderr = FALSE)
  res[[id]] <- tibble(id, mutation = M[[id]][[1]], result = if (st != 0) "DETECTED" else "NOT DETECTED")
  cat(id, res[[id]]$result, "\n")
}
out <- bind_rows(res); print(as.data.frame(out), right = FALSE)
dir_create("tests/phase0b"); write_csv(out, "tests/phase0b/last_s11_mutations.csv")
cat(sprintf("\n%d/%d mutations detected\n", sum(out$result == "DETECTED"), nrow(out)))
if (any(out$result != "DETECTED")) quit(status = 1)
