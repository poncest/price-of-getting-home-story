# =============================================================================
# PGH · Phase 2 mutation check (offline, synthetic data only) — P2-2
# Run from the project root:   Rscript tests/phase2/run_p2_mutations.R
# Each mutation copies R/functions/p2_tests.R to a temporary file, applies one
# deliberate defect (every pattern must occur exactly once) and runs
# tests/phase2/run_p2_tests.R against it (PGH_P2_SRC). Expect every mutation
# detected. The real R/functions/p2_tests.R is never modified.
# =============================================================================

suppressPackageStartupMessages({ library(tibble); library(dplyr); library(readr); library(fs) })
src <- readLines("R/functions/p2_tests.R", warn = FALSE) |> paste(collapse = "\n")
M <- list(
  M01 = list("era guard disabled (K2/K3)", c('if (any(df$era != "DB1B" | is.na(df$era))) stop(' = 'if (FALSE) stop(')),
  M02 = list("fare period guard disabled (K2, after 2025Q2)", c('for (c in pq) if (any(q_num(df[[c]]) > q_num(P2_FARE_END), na.rm = TRUE)) stop(' = 'for (c in pq) if (FALSE) stop(')),
  M03 = list("restricted-file guard disabled (R2/R7)", c('if (grepl("_restricted", basename(f))) stop(' = 'if (FALSE) stop(')),
  M04 = list("W-f: zero to zero treated as insufficient (C1)", c('ifelse(start == 0 & end == 0, "zero to zero (unchanged by convention)",' = 'ifelse(FALSE, "zero to zero (unchanged by convention)",')),
  M05 = list("W-b: per-calendar-quarter condition dropped", c('sufficient = nrow(d) >= win$min_n && all(per_q >= 2)' = 'sufficient = nrow(d) >= win$min_n')),
  M06 = list("Q6 W1 uses > instead of >=", c('links$largest_weight_multiplier >= cut$w1' = 'links$largest_weight_multiplier > cut$w1')),
  M07 = list("Q6 usability: W1 no longer excludes C3", c('u3 <- u2 & !w1' = 'u3 <- u2')),
  M08 = list("T1b clean-span check dropped (Q6-2)", c(' && all(lk[[paste0("usable_", tolower(comp))]])' = '')),
  M09 = list("MRSD uses a mean (R8)", c('median(abs(seasonal_ratio - 1))' = 'mean(abs(seasonal_ratio - 1))')),
  M10 = list("MRSD denominator = median of quarterly medians, not frozen F3", c('mrsd = if (n() == 4L && !anyNA(seasonal_ratio)) median(abs(seasonal_ratio - 1))' = 'mrsd = if (n() == 4L && !anyNA(median_real)) median(abs(median_real / median(median_real) - 1))')),
  M11 = list("L1 any-Disagree rule replaced", c('p2_lens_l1 <- function(st) if (any(st == "Disagree")) "Disagree" else' = 'p2_lens_l1 <- function(st) if (FALSE) "Disagree" else')),
  M12 = list("cap (a) needs three Disagree lenses", c('sum(lenses == "Disagree") >= 2' = 'sum(lenses == "Disagree") >= 3')),
  M13 = list("rule F ignored (cap d)", c('d = !is.null(rule_f) && !identical(rule_f, "Agree")' = 'd = FALSE')),
  M14 = list("rule C: one Supported co-primary suffices", c('else if (all(o == "Supported")) "Supported"\n  else if (any(o %in% c("Supported", "Limited support"))) "Limited support"' = 'else if (any(o == "Supported")) "Supported"\n  else if (any(o %in% c("Supported", "Limited support"))) "Limited support"')),
  M15 = list("rule H4: island insufficiency not checked first", c('if (island == "Insufficient evidence") "Insufficient evidence"' = 'if (FALSE) "Insufficient evidence"')),
  M16 = list("rule H0: window sensitivity ignored", c('if (isTRUE(window_det) || isTRUE(cutoff_sensitive) || isTRUE(rule_f_det))' = 'if (isTRUE(cutoff_sensitive) || isTRUE(rule_f_det))')),
  M17 = list("Q6-5 circular: sensitivity cap inside the provisional step (C2)", c('prov = p2_outcome(min_ok, rc$change, "level", 1, ln$lenses, FALSE, ln$rule_f)$outcome' = 'prov = p2_outcome(min_ok, rc$change, "level", 1, ln$lenses, TRUE, ln$rule_f)$outcome')),
  M18 = list("no-service months treated as missing access data (C3)", c('if (nrow(x) != 12 || any(x$month_status == "incomplete month")' = 'if (nrow(x) != 12 || any(x$month_status != "service")')),
  M19 = list("stage A boundary check disabled", c('bad <- intersect(names(df), P2_STATISTIC_COLUMNS)' = 'bad <- character()')),
  M20 = list("R8 output guard disabled", c('bad <- grep(P2_R8_PATTERN, names(df), value = TRUE, ignore.case = TRUE)' = 'bad <- character()')),
  M21 = list("I-1: zero-change links counted as negative", c('neg = sum(lv < 0)' = 'neg = sum(lv <= 0)')),
  M22 = list("I-9: E2 fare component dropped", c('e2 <- bind_rows(e2_cap, e2_fare)' = 'e2 <- bind_rows(e2_cap)')))
res <- list()
for (id in names(M)) {
  s <- src; ok_pat <- TRUE
  for (k in seq_along(M[[id]][[2]])) {
    pat <- names(M[[id]][[2]])[k]; n <- lengths(regmatches(s, gregexpr(pat, s, fixed = TRUE)))
    if (n != 1) { ok_pat <- FALSE; break }
    s <- sub(pat, M[[id]][[2]][[k]], s, fixed = TRUE)
  }
  if (!ok_pat) { res[[id]] <- tibble(id, mutation = M[[id]][[1]], result = "PATTERN NOT FOUND ONCE"); cat(id, "PATTERN NOT FOUND ONCE\n"); next }
  f <- tempfile(fileext = ".R"); writeLines(s, f)
  st <- system2("Rscript", "tests/phase2/run_p2_tests.R", env = paste0("PGH_P2_SRC=", f), stdout = FALSE, stderr = FALSE)
  res[[id]] <- tibble(id, mutation = M[[id]][[1]], result = if (st != 0) "DETECTED" else "NOT DETECTED")
  cat(id, res[[id]]$result, "\n")
}
out <- bind_rows(res); print(as.data.frame(out), right = FALSE)
write_csv(out, "tests/phase2/last_p2_mutations.csv")
cat(sprintf("\n%d/%d mutations detected\n", sum(out$result == "DETECTED"), nrow(out)))
if (any(out$result != "DETECTED")) quit(status = 1)
