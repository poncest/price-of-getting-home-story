# =============================================================================
# PGH · Phase 0B S10 mutation check (offline, synthetic data only)
# Run from the project root:   Rscript tests/phase0b/run_s10_mutations.R
# Each mutation copies R/functions/s10.R to a temporary file, applies one
# deliberate defect (every pattern must occur exactly once), and runs
# tests/phase0b/run_s10_tests.R against it (PGH_S10_SRC). A mutation is
# DETECTED when the test suite fails. Expect every mutation detected.
# The real R/functions/s10.R is never modified. About 20 s per mutation.
# =============================================================================

suppressPackageStartupMessages({ library(tibble); library(dplyr); library(readr); library(fs) })
src <- readLines("R/functions/s10.R", warn = FALSE) |> paste(collapse = "\n")
M <- list(
  M01 = list("inclusive range -> exclusive", c("if (v >= min(ref_primary) && v <= max(ref_primary)) return(V_NC)" = "if (v > min(ref_primary) && v < max(ref_primary)) return(V_NC)")),
  M02 = list("sensitive verdict reported as not contradicted", c("if (v >= min(ref_all) && v <= max(ref_all)) return(V_SEN)" = "if (v >= min(ref_all) && v <= max(ref_all)) return(V_NC)")),
  M03 = list("minimum reference 8 -> 7", c("S10_MIN_REF        <- 8L" = "S10_MIN_REF        <- 7L")),
  M04 = list("insufficiency checked on the primary reference only", c("if (length(ref_primary) < S10_MIN_REF || length(ref_all) < S10_MIN_REF) return(V_INS)" = "if (length(ref_primary) < S10_MIN_REF) return(V_INS)")),
  M05 = list("overall favourable if ANY row is not contradicted", c("!anyNA(verdicts$verdict) && all(verdicts$verdict == V_NC)" = "!anyNA(verdicts$verdict) && any(verdicts$verdict == V_NC)")),
  M06 = list("overall ignores the row count (extra rows)", c("length(units) > 0 && nrow(verdicts) == nrow(exp) &&" = "length(units) > 0 &&")),
  M07 = list("basket weights inverted (Q3/Q2)", c("unname(s1[b$Origin] / s2[b$Origin])" = "unname(s2[b$Origin] / s1[b$Origin])")),
  M08 = list("Q3 term not reweighted", c("m2 <- wmedian(b$fare_real, w2)" = "m2 <- wmedian(b$fare_real, b$Passengers)")),
  M09 = list("Q2 term not restricted to the basket", c("a <- a[a$Origin %in% basket, , drop = FALSE]; b <- b[" = "a <- a; b <- b[")),
  M10 = list("HRDT median -> mean", c("md <- stats::median(ref)" = "md <- mean(ref)")),
  M11 = list("COVID shock ends 2021Q1", c('covid = c("2020Q2", "2021Q2")' = 'covid = c("2020Q2", "2021Q1")')),
  M12 = list("C4 skipped", c("if (isTRUE(c4) || length(v) != 1 || !is.finite(v)) return(V_C4)" = "if (FALSE) return(V_C4)")),
  M13 = list("leak scan disabled", c('leak_scan_text <- function(text, tokens) intersect(decimal_tokens(paste(text, collapse = "\\n")), tokens)' = "leak_scan_text <- function(text, tokens) character()")),
  M14 = list("eligibility ignores the denominator", c('mutate(supported = in_denominator %in% TRUE & fare_status == "supported")' = 'mutate(supported = fare_status == "supported")')),
  M15 = list("G02 archive gate skipped", c("TRUE, all(g2)," = "TRUE, TRUE,", "if (!all(g2)) { e$note_fail" = "if (FALSE) { e$note_fail")),
  M16 = list("tolerance used in the verdict", c("if (v >= min(ref_primary) && v <= max(ref_primary))" = "if (v >= min(ref_primary) - S10_NEAR && v <= max(ref_primary) + S10_NEAR)")),
  M17 = list("primary reference includes shock comparisons", c("rp <- rf$value[rf$primary]; ra <- rf$value" = "rp <- rf$value; ra <- rf$value")),
  M18 = list("all-periods reference excludes the primary pairs (nesting broken)", c("rp <- rf$value[rf$primary]; ra <- rf$value" = "rp <- rf$value[rf$primary]; ra <- rf$value[!rf$primary]")),
  M19 = list("I09 reproduction check skipped", c("all(cmp$same), glue(" = "TRUE, glue(", "if (!all(cmp$same)) {" = "if (FALSE) {")),
  M20 = list("S10 invalidates S9 outputs too", c('dir_ls(out, regexp = "/s10_[^/]*$", recurse = FALSE)' = 'dir_ls(out, regexp = "/s[0-9]+[a-z]?_[^/]*$", recurse = FALSE)')),
  M21 = list("dollar medians not scanned", c("leak_tokens(props, c(v$m1, v$m2, r$m1, r$m2))" = "leak_tokens(props)")),
  M22 = list("approval 3 ignores the rule outcome", c("if (!identical(decision, dec$rule_outcome))" = "if (FALSE)")),
  M23 = list("approval 3 leak gate removed", c("if (length(hits)) return(list(ok = FALSE" = "if (FALSE) return(list(ok = FALSE")),
  M24 = list("origin attachment identity check removed", c('if (!same) stop("S10: origin' = 'if (FALSE) stop("S10: origin')),
  M25 = list("unexpected undefined statistics silently excluded", c('pairs[pairs$reason == "undefined statistic", c("unit", "statistic", "role", "p1", "p2")]' = 'pairs[FALSE, c("unit", "statistic", "role", "p1", "p2")]')))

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
  st <- system2("Rscript", "tests/phase0b/run_s10_tests.R", env = paste0("PGH_S10_SRC=", f), stdout = FALSE, stderr = FALSE)
  res[[id]] <- tibble(id, mutation = M[[id]][[1]], result = if (st != 0) "DETECTED" else "NOT DETECTED")
  cat(id, res[[id]]$result, "\n")
}
out <- bind_rows(res); print(as.data.frame(out), right = FALSE)
dir_create("tests/phase0b"); write_csv(out, "tests/phase0b/last_s10_mutations.csv")
cat(sprintf("\n%d/%d mutations detected\n", sum(out$result == "DETECTED"), nrow(out)))
if (any(out$result != "DETECTED")) quit(status = 1)
