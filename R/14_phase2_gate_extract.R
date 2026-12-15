# =============================================================================
# PGH · Phase 2 gate — RG-1 remediation, option (a): read-only extraction
# -----------------------------------------------------------------------------
# Owner-authorized 2026-12-12 (PGH_09; decisions/2026-12-12_phase2_gate.md §2).
#
#   Rscript tests/phase2/run_p2_gate_extract_tests.R          # synthetic tests first
#   Rscript R/14_phase2_gate_extract.R --confirm-owner-authorized
#
# What it does, without reimplementing any rule:
#   1. Sources the frozen R/functions/p2_tests.R unchanged (md5 checked).
#   2. Runs the frozen p2_stage_b() on the same 11 manifest-verified inputs, with
#      an in-memory exit tracer that captures the function's own local objects
#      (h1, h2, h3, h4p). Nothing in the file is modified.
#   3. Writes the objects Stage B computed but did not report:
#        H1 and H0-price provisional outcomes per cut-off set, cut-off-sensitive
#        flags and final (capped) outcomes; H4-price provisional outcomes per
#        cut-off set; H0 per co-primary for access and seasonality.
#   4. Verifies completeness, that every final outcome equals Stage B run B1, and
#      that the re-run outputs are byte-identical to B1 (manifest md5).
# Outputs: outputs/phase2/gate/ (gitignored). The p2g_ tables hold outcome labels
# only (no fare value). Exit status 1 on any mismatch or incompleteness: the
# discrepancy is reported and no rule is changed.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tibble); library(fs) })
P2_FROZEN_MD5 <- "8be2b2e18e1006694c9ddd70e543669a"            # P2-2 revision 2

p2_gate_capture <- function(root, rerun_dir, integrity_fun) {
  cap <- new.env()
  trace("p2_stage_b", exit = bquote(assign("captured", environment(), envir = .(cap))), print = FALSE, where = globalenv())
  on.exit(untrace("p2_stage_b", where = globalenv()), add = TRUE)
  res <- p2_stage_b(root, rerun_dir, integrity_fun)
  list(res = res, env = cap$captured)
}
split_prov <- function(x) { p <- strsplit(strsplit(x, "; ", fixed = TRUE)[[1]], ": ", fixed = TRUE)
  tibble(cutoffs = vapply(p, `[`, "", 1), provisional_outcome = vapply(p, `[`, "", 2)) }

p2_gate_extract <- function(root, out, b1_dir, integrity_fun = p2_integrity, frozen_src = path(root, "R/functions/p2_tests.R")) {
  dir_create(out); checks <- list()
  ck <- function(id, item, ok, detail = "") checks[[length(checks) + 1]] <<- tibble(id, item, result = if (isTRUE(ok)) "PASS" else "FAIL", detail = as.character(detail))
  md5_before <- unname(tools::md5sum(frozen_src))
  ck("X0", "Frozen p2_tests.R md5 is P2-2 revision 2", identical(md5_before, P2_FROZEN_MD5), md5_before)
  rerun <- path(out, "stage_b_rerun")
  cp <- p2_gate_capture(root, rerun, integrity_fun)
  if (isTRUE(cp$res$blocking_fail)) { ck("X1", "Integrity (§3) in the re-run", FALSE, "blocking"); r <- bind_rows(checks); write_csv(r, path(out, "p2g_checks.csv")); return(list(ok = FALSE, checks = r)) }
  ck("X1", "Integrity (§3) in the re-run", all(cp$res$integrity$result == "PASS"), paste0(sum(cp$res$integrity$result == "PASS"), "/", nrow(cp$res$integrity)))
  e <- cp$env; units <- names(e$h1); cfg <- names(p2_q6_configs()); ap <- setdiff(units, P2_ISLAND)
  # H1 and H0-price: provisional per cut-off set, sensitivity flag, final (capped)
  h1p <- bind_rows(lapply(units, function(u) split_prov(e$h1[[u]]$row$provisional) |>
    mutate(hypothesis = "H1", dimension = "price", unit = u, cutoff_sensitive = e$h1[[u]]$row$cutoff_sensitive, final_outcome = e$h1[[u]]$row$outcome, .before = 1)))
  h0p <- bind_rows(lapply(units, function(u) split_prov(e$h1[[u]]$h0$provisional) |>
    mutate(hypothesis = "H0", dimension = "price", unit = u, cutoff_sensitive = e$h1[[u]]$h0$cutoff_sensitive, final_outcome = e$h1[[u]]$h0$outcome, .before = 1)))
  # H4-price: provisional per cut-off set as computed inside p2_stage_b (h4p)
  h4p <- tibble(hypothesis = "H4", dimension = "price", unit = "airports vs island-wide", cutoffs = names(e$h4p$provisional),
                provisional_outcome = unname(e$h4p$provisional), cutoff_sensitive = e$h4p$sensitive, final_outcome = e$h4p$final)
  # H0 per co-primary (access: T2a, T2b; seasonality: T3a, T3b), combined as in Stage B
  cop <- bind_rows(lapply(units, function(u) bind_rows(
    tibble(dimension = "access", unit = u, measure = c(e$h2[[u]]$a$row$measure, e$h2[[u]]$b$row$measure), h0_coprimary_outcome = c(e$h2[[u]]$a$h0, e$h2[[u]]$b$h0),
           h0_combined_final = p2_h0_combine(e$h2[[u]]$a$h0, e$h2[[u]]$b$h0)),
    tibble(dimension = "seasonality", unit = u, measure = c(e$h3[[u]]$a$row$measure, e$h3[[u]]$b$row$measure), h0_coprimary_outcome = c(e$h3[[u]]$a$h0, e$h3[[u]]$b$h0),
           h0_combined_final = p2_h0_combine(e$h3[[u]]$a$h0, e$h3[[u]]$b$h0))))) |> mutate(hypothesis = "H0", .before = 1)
  # completeness
  ck("X2", "H1 provisional: 9 cut-off sets x every unit", nrow(h1p) == 9L * length(units) && all(table(h1p$unit) == 9L) && setequal(unique(h1p$cutoffs), cfg), nrow(h1p))
  ck("X3", "H0-price provisional: 9 cut-off sets x every unit, with flag and final", nrow(h0p) == 9L * length(units) && all(table(h0p$unit) == 9L) && setequal(unique(h0p$cutoffs), cfg) && !anyNA(h0p$cutoff_sensitive), nrow(h0p))
  ck("X4", "H4-price provisional: 9 cut-off sets, with flag and final", nrow(h4p) == 9L && setequal(h4p$cutoffs, cfg), nrow(h4p))
  ck("X5", "H0 per co-primary: 2 measures x 2 dimensions x every unit", nrow(cop) == 4L * length(units) && !anyNA(cop$h0_coprimary_outcome), nrow(cop))
  ck("X6", "Every label is one of the four outcomes", all(c(h1p$provisional_outcome, h1p$final_outcome, h0p$provisional_outcome, h0p$final_outcome, h4p$provisional_outcome,
                                                            h4p$final_outcome, cop$h0_coprimary_outcome, cop$h0_combined_final) %in% P2_OUTCOMES))
  # Q6-5 consistency: final = primary provisional, capped once if sensitive
  capped <- function(d) d |> group_by(unit) |> summarise(ok = { pr <- provisional_outcome[cutoffs == "primary"]; s <- any(provisional_outcome[cutoffs != "primary"] != pr)
    identical(s, first(cutoff_sensitive)) && identical(first(final_outcome), if (s && pr == "Supported") "Limited support" else pr) }, .groups = "drop")
  ck("X7", "Q6-5 consistency (H1, H0-price, H4-price): sensitivity flag and final outcome follow from the provisional outcomes", all(capped(h1p)$ok) && all(capped(h0p)$ok) && all(capped(h4p)$ok))
  # agreement with Stage B run B1
  b1o <- read_csv(path(b1_dir, "p2b_outcomes.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
  b1a <- read_csv(path(b1_dir, "p2b_assessments.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
  k <- function(d) paste(d$hypothesis, d$dimension, d$unit)
  fin <- bind_rows(distinct(h1p, hypothesis, dimension, unit, final_outcome), distinct(h0p, hypothesis, dimension, unit, final_outcome),
                   distinct(h4p, hypothesis, dimension, unit, final_outcome), distinct(cop, hypothesis, dimension, unit, final_outcome = h0_combined_final))
  fin$key <- k(fin); mm <- left_join(fin, transmute(b1o, key = k(b1o), b1 = outcome), by = "key")
  ck("X8", "Every extracted final outcome equals Stage B B1 (p2b_outcomes)", all(!is.na(mm$b1)) && all(mm$final_outcome == mm$b1),
     paste(sum(mm$final_outcome == mm$b1, na.rm = TRUE), "/", nrow(mm), if (any(mm$final_outcome != mm$b1 | is.na(mm$b1))) paste("differ:", paste(mm$key[mm$final_outcome != mm$b1 | is.na(mm$b1)], collapse = "; ")) else ""))
  ra <- read_csv(path(rerun, "p2b_assessments.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
  ck("X9", "Re-run assessment outcomes equal B1 (20 primary assessments)", identical(ra$outcome, b1a$outcome), paste(sum(ra$outcome == b1a$outcome), "/", nrow(b1a)))
  rp <- p2_repro(b1_dir, rerun); ck("X10", "Re-run outputs byte-identical to B1 (manifest md5)", rp$ok, paste(rp$files, "files"))
  ck("X11", "Frozen p2_tests.R unchanged after the extraction", identical(unname(tools::md5sum(frozen_src)), md5_before))
  outs <- list(p2g_provisional_h1 = h1p, p2g_provisional_h0_price = h0p, p2g_provisional_h4_price = h4p, p2g_h0_coprimary = cop)
  for (n in names(outs)) { p2_assert_r8(outs[[n]], n); write_csv(outs[[n]], path(out, paste0(n, ".csv"))) }
  r <- bind_rows(checks); write_csv(r, path(out, "p2g_checks.csv"))
  list(ok = all(r$result == "PASS"), checks = r, outputs = outs)
}

if (sys.nframe() == 0L) {
  source("R/functions/p2_tests.R")
  args <- commandArgs(trailingOnly = TRUE)
  if (!"--confirm-owner-authorized" %in% args) { cat("Refused: needs --confirm-owner-authorized (RG-1 remediation, owner-authorized).\n"); quit(status = 2) }
  out <- "outputs/phase2/gate"; b1 <- "outputs/phase2/stage_b/B1"
  if (dir_exists(path(out, "stage_b_rerun"))) { cat("Refused: outputs/phase2/gate/stage_b_rerun exists.\n"); quit(status = 2) }
  if (!dir_exists(b1)) { cat("Refused: Stage B run B1 not found.\n"); quit(status = 2) }
  r <- tryCatch(p2_gate_extract(".", out, b1), error = function(err) { cat("Extraction stopped (decimal numbers redacted):", gsub("-?[0-9]+\\.[0-9]+", "<number redacted>", conditionMessage(err)), "\n"); quit(status = 1) })
  print(as.data.frame(r$checks[, c("id", "result", "detail")]), right = FALSE)
  cat(sprintf("\nRG-1 extraction: %d/%d checks PASS%s\n", sum(r$checks$result == "PASS"), nrow(r$checks), if (r$ok) "" else " — DISCREPANCY: stop and report; no rule changed"))
  if (!r$ok) quit(status = 1)
}
