# =============================================================================
# PGH · Phase 2 gate — RG-1 extraction tests (offline, synthetic data only)
# Run from the project root:   Rscript tests/phase2/run_p2_gate_extract_tests.R
# Builds the synthetic Phase 1 project of tests/phase2/run_p2_tests.R (its fixture
# section is evaluated unchanged), runs the frozen p2_stage_b() as run "B1", then
# R/14_phase2_gate_extract.R. G01-G06: completeness, provisional vs final, Q6-5
# consistency, agreement with B1, byte-identical re-run, frozen code untouched,
# fail-on-discrepancy. Writes only to a temporary directory and
# tests/phase2/last_p2_gate_extract_results.csv.
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
src <- readLines(path(ROOT, "tests/phase2/run_p2_tests.R"), warn = FALSE)
eval(parse(text = src[seq_len(grep("^A <- safe", src)[1] - 1L)]), envir = globalenv())     # fixture + helpers, unchanged
results <- list()                                                                            # fresh results for this file
source(path(ROOT, "R/14_phase2_gate_extract.R"))
frozen <- path(ROOT, "R/functions/p2_tests.R"); md5_0 <- unname(tools::md5sum(frozen))
B1 <- path(tmp, "B1"); invisible(p2_stage_b(P, B1, integ_stub)); b1_md5 <- tools::md5sum(dir_ls(B1))
G <- path(tmp, "gate"); X <- safe(p2_gate_extract(P, G, B1, integ_stub, frozen))
check("G01", "Extraction on the synthetic project: all checks PASS (frozen md5, integrity, completeness X2-X6, Q6-5 consistency X7, finals = B1 X8, assessments = B1 X9, byte-identical re-run X10, frozen code unchanged X11)",
      isTRUE(X$ok) && nrow(X$checks) == 12 && all(X$checks$result == "PASS"), paste(X$checks$id[X$checks$result != "PASS"], collapse = ","))
o <- X$outputs
check("G02", "Completeness: H1 and H0-price provisional 9 cut-off sets x 4 units (36 each, with flag and final); H4-price 9; H0 per co-primary 16 (access T2a/T2b, seasonality T3a/T3b per unit)",
      nrow(o$p2g_provisional_h1) == 36 && nrow(o$p2g_provisional_h0_price) == 36 && nrow(o$p2g_provisional_h4_price) == 9 && nrow(o$p2g_h0_coprimary) == 16 &&
        all(c("provisional_outcome", "cutoff_sensitive", "final_outcome") %in% names(o$p2g_provisional_h0_price)))
b1o <- read_csv(path(B1, "p2b_outcomes.csv"), show_col_types = FALSE)
h0i <- o$p2g_provisional_h0_price[o$p2g_provisional_h0_price$unit == P2_ISLAND, ]
check("G03", "Provisional vs final distinguished: the BQN H1 case is cut-off sensitive in the fixture (an alternative provisional outcome differs) and its final is capped once; island-wide H0-price final equals B1",
      any(o$p2g_provisional_h1$cutoff_sensitive) && all(o$p2g_provisional_h1$final_outcome[o$p2g_provisional_h1$unit == "BQN"] == "Limited support") &&
        "Supported" %in% o$p2g_provisional_h1$provisional_outcome[o$p2g_provisional_h1$unit == "BQN" & o$p2g_provisional_h1$cutoffs == "primary"] &&
        unique(h0i$final_outcome) == b1o$outcome[b1o$hypothesis == "H0" & b1o$dimension == "price" & b1o$unit == P2_ISLAND])
check("G04", "Outputs carry outcome labels only (no statistic or fare column); B1 untouched; frozen p2_tests.R md5 unchanged; tracer removed after the run",
      !any(vapply(o, function(d) length(intersect(names(d), setdiff(P2_STATISTIC_COLUMNS, c("outcome", "provisional_outcome", "band", "direction")))) > 0, logical(1))) && identical(tools::md5sum(dir_ls(B1)), b1_md5) &&
        identical(unname(tools::md5sum(frozen)), md5_0) && !inherits(p2_stage_b, "functionWithTrace"))
B1x <- path(tmp, "B1x"); dir_copy(B1, B1x); ox <- read_csv(path(B1x, "p2b_outcomes.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
ox$outcome[ox$hypothesis == "H0" & ox$dimension == "access" & ox$unit == "SJU"] <- "Limited support"; write_csv(ox, path(B1x, "p2b_outcomes.csv"))
Xb <- safe(p2_gate_extract(P, path(tmp, "gate_x"), B1x, integ_stub, frozen))
check("G05", "Stop rule: a Stage B outcome that differs from the extracted final -> X8 FAIL naming the outcome, overall not OK, checks file written",
      isFALSE(Xb$ok) && Xb$checks$result[Xb$checks$id == "X8"] == "FAIL" && grepl("H0 access SJU", Xb$checks$detail[Xb$checks$id == "X8"]) && file_exists(path(tmp, "gate_x/p2g_checks.csv")))
integ_bad <- function(root) mutate(integ_stub(root), result = replace(result, 4, "FAIL"))
Xc <- safe(p2_gate_extract(P, path(tmp, "gate_c"), B1, integ_bad, frozen))
check("G06", "Fail-closed: an integrity failure in the re-run -> not OK, no p2g_ outcome tables written",
      isFALSE(Xc$ok) && !file_exists(path(tmp, "gate_c/p2g_provisional_h0_price.csv")))
res <- bind_rows(results); print(as.data.frame(res[, c("id", "result")]), right = FALSE)
for (i in which(res$result != "PASS")) cat("\nFAIL", res$id[i], ":", res$detail[i], "\n")
write_csv(res, path(ROOT, "tests/phase2/last_p2_gate_extract_results.csv"))
cat(sprintf("\nRG-1 extraction tests: %d/%d PASS\n", sum(res$result == "PASS"), nrow(res)))
if (any(res$result != "PASS")) quit(status = 1)
