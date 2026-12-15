# =============================================================================
# PGH · Phase 0B S11 (readiness gate) regression tests (offline, synthetic only)
# Run from the project root:   Rscript tests/phase0b/run_s11_tests.R
# A fake project (its own git repository in a temporary directory) with fake
# closure records, archives, approvals and outputs; defected one fault at a
# time (T1-T12 of the S11 decisions record). Never touches the real project.
# PGH_S11_SRC (optional) points to an alternative s11.R (mutation testing).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
S11_SRC <- Sys.getenv("PGH_S11_SRC", path(ROOT, "R/functions/s11.R"))
for (f in c("R/functions/provenance.R", "R/functions/cpi.R", "R/functions/acquire_0b.R", "R/functions/s5_checks.R", "R/functions/s6_s7.R",
            "R/functions/wquantile.R", "R/functions/s9.R", "R/functions/s10.R", "R/config_phase0b.R")) sys.source(path(ROOT, f), envir = globalenv())
sys.source(S11_SRC, envir = globalenv())
results <- list()
check <- function(id, scenario, ok, detail = "") {
  ok <- tryCatch(isTRUE(ok), error = function(e) { detail <<- paste("error:", conditionMessage(e)); FALSE })
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (ok) "PASS" else "FAIL", detail = paste(as.character(detail), collapse = " "))
}
tmp <- path(tempdir(), paste0("pgh_s11_", sample.int(1e8, 1))); proj <- path(tmp, "proj"); dir_create(proj)
old <- setwd(proj)
G <- function(...) invisible(suppressWarnings(system2("git", c("-c", "user.name=t", "-c", "user.email=t@t", ...), stdout = FALSE, stderr = FALSE)))
O <- "outputs/phase0b"; EV <- "decisions/evidence"; APR <- path(EV, "s9_stage_approvals.csv"); APR10 <- path(EV, "s10_approval.csv")
dir_create(c(O, path("R/functions"), path(S11_STAGES$archive)))
file_copy(path(ROOT, "R/functions/s9.R"), "R/functions/s9.R"); file_copy(path(ROOT, "R/functions/s10.R"), "R/functions/s10.R")

# ---- fake outputs (values are synthetic) --------------------------------
wc <- function(x, f) write_csv(x, path(O, f))
wc(tibble(period_q = "2025Q4", cpi_q_linear = 324.2), "s9a_cpi.csv")
wc(tibble(airport = "SJU", med_linear = 312.4567, med_geometric = 312.4579), "s9a_levels.csv")
wc(tibble(airport = "SJU", change_linear = 0.0731, change_geometric = 0.0732), "s9a_changes.csv")
wc(tibble(material = FALSE, rule_outcome = "linear", levels_compared = 4), "s9a_decision.csv")
wc(tibble(airport = "SJU", med_base = 287.65, med_alt = 288.91, diff_dollars = 1.26, diff_rel = 0.004380), "s9b_cells.csv")
wc(tibble(airport = "SJU", change_base = 0.0612, change_alt = 0.0619, diff_pp = 0.000700), "s9b_changes.csv")
wc(tibble(rule = "a1", material = FALSE), "s9b_criteria.csv")
wc(tibble(rule_outcome = "nominal25", basis = "not material", a2_note = "", cpi_method = "linear", d7_approval_id = "1"), "s9b_decision.csv")
cells <- bind_rows(expand_grid(airport = c("BQN", "PSE", "SJU"), period_q = c("2024Q1", "2024Q2")) |> mutate(era = "DB1B"),
                   tibble(airport = c("BQN", "PSE", "SJU"), period_q = "2025Q3", era = "DB1C"),
                   tibble(airport = c("BQN", "PSE", "SJU"), period_q = "2026Q3", era = "DB1C")) |>
  mutate(in_denominator = period_q != "2026Q3", fare_status = case_when(period_q == "2026Q3" ~ INCOMPLETE_Q, airport == "BQN" & period_q == "2024Q2" ~ "insufficient sample", TRUE ~ "supported"),
         records = if_else(period_q == "2026Q3", 0L, 400L), sampled_pax = if_else(period_q == "2026Q3", 0L, 1500L), records_inscope = records, sampled_pax_inscope = sampled_pax)
wc(cells, "s9c_coverage_cells.csv")
wc(tibble(scope = "all eras", airport = "all", expected_cells = 9L, supported = 8L, coverage = 8 / 9, meets_95 = FALSE), "s9c_coverage_summary.csv")
wc(tibble(airport = "BQN", era = "DB1B", year = 2024L, fallback_needed = TRUE, annual_status = "supported"), "s9c_annual_fallback.csv")
wc(tibble(airport = character()), "s9c_status_changes.csv")
wc(tibble(unit = "SJU", statistic = "S-b", m1 = 301.27, m2 = 322.84, value = 0.071597), "s10_values.csv")
wc(tibble(unit = "SJU", statistic = "S-b", year = 2015L, m1 = 255.13, m2 = 271.66, value = 0.064790), "s10_reference.csv")
wc(tibble(unit = "SJU", excluded_share_q1 = 0.031250, excluded_share_q2 = 0.052631), "s10_basket.csv")
wc(tibble(unit = "SJU", statistic = "S-b", ref_median = 0.041234, hrdt_up = 0.052345, hrdt_down = 0.033456, target_value = 0.071597), "s10_hrdt.csv")
wc(tibble(unit = "SJU", statistic = "S-b", verdict = V_NC), "s10_verdicts.csv")
wc(tibble(overall_verdict = OVERALL_NE, rule_outcome = "not_established", d7_approval_id = "1", d4_approval_id = "2"), "s10_decision.csv")
wc(tibble(id = c("S10-G01", "S10-I09"), status = "PASS"), "s10_checks.csv")
# ---- records, approvals, archives ----------------------------------------
dir_create("decisions"); for (r in c("d7", "d4", "d5")) writeLines(glue("# {r} decision (test)"), glue("decisions/{r}.md"))
invisible(approve_stage("d7", "linear", "decisions/d7.md", O, APR)); invisible(approve_stage("d4", "nominal25", "decisions/d4.md", O, APR))
a10 <- approve_s10("not_established", "decisions/d5.md", O, APR10, APR)
arch <- function(st, files) { a <- S11_STAGES$archive[S11_STAGES$stage == st]; for (f in files) file_copy(path(O, f), path(a, f), overwrite = TRUE); a }
lists <- list("S6/S7" = character(), S8 = character(), S9a = c("s9a_cpi.csv", "s9a_levels.csv", "s9a_changes.csv", "s9a_decision.csv"),
              S9b = c("s9b_cells.csv", "s9b_changes.csv", "s9b_criteria.csv", "s9b_decision.csv"),
              S9c = c("s9c_coverage_cells.csv", "s9c_coverage_summary.csv", "s9c_annual_fallback.csv", "s9c_status_changes.csv"),
              S10 = c("s10_values.csv", "s10_reference.csv", "s10_basket.csv", "s10_hrdt.csv", "s10_verdicts.csv", "s10_decision.csv", "s10_checks.csv"))
lists$Tails <- character()
write_csv(tibble(id = c(S11_TAILS_REQUIRED, "T5-B01"), decision = "t", check = "t", blocking = c(rep(TRUE, length(S11_TAILS_REQUIRED)), FALSE),
                 status = c(rep("PASS", length(S11_TAILS_REQUIRED)), "INFO"), detail = ""), path(S11_STAGES$archive[S11_STAGES$stage == "Tails"], "tails_checks.csv"))
write_closure <- function(st) { a <- S11_STAGES$archive[S11_STAGES$stage == st]; f <- dir_ls(a, type = "file")
  writeLines(c(glue("# {st} closure (test)"), "", "```", paste0(prov_md5(f), "  ", path_file(f)), "```"), S11_STAGES$closure[S11_STAGES$stage == st]) }
for (st in names(lists)) {
  a <- if (length(lists[[st]])) arch(st, lists[[st]]) else S11_STAGES$archive[S11_STAGES$stage == st]
  writeLines(glue("{st} evidence"), path(a, "note.txt"))
  f <- dir_ls(a, type = "file"); blk <- paste0(prov_md5(f), "  ", path_file(f))
  writeLines(c(glue("# {st} closure (test)"), "", "```", blk, "```"), S11_STAGES$closure[S11_STAGES$stage == st])
}
a10d <- S11_STAGES$archive[S11_STAGES$stage == "S10"]; f10 <- dir_ls(a10d, type = "file")
writeLines(paste0(prov_md5(f10), "  ", path_file(f10)), S11_S10_MD5)
writeLines(c("# S5", "## Verdict: PASS — all blocking checks passed", "| S5-T01 | D1-a | Every month | yes | PASS | 201/201 months |"), S11_TRACKED[1])
writeLines("register_id,source", S11_TRACKED[2]); writeLines("x", S11_TRACKED[3]); writeLines("# sources", "DATA_SOURCES.md")
writeLines(c("# plan", "", "**AC18 status:** **closed 2026-12-11 as \"not established\"** (test)."), "_PLAN.md")
writeLines(c("# status", "", "## Standalone eligibility screen", "", "| # | Check | Status | Evidence |", "|---|---|---|---|",
             glue("| {1:7} | check | Pass | e |"), "", "## Implementation status", "| 6 | — | Progress check | — |"), "_STATUS.md")
writeLines("**Status:** **UNRESOLVED.**", "decisions/2026-12-10_db1c_v_yield.md")
for (p in unique(trimws(unlist(strsplit(S11_CRITERIA$pointers, ";"))))) if (nzchar(p) && !file_exists(p)) { dir_create(path_dir(p)); writeLines("evidence (test)", p) }
writeLines(c("outputs/", "tests/"), ".gitignore")
G("init", "-q"); G("add", "-A"); G("commit", "-q", "-m", "fake")
EXP <- c(supported = 8L, expected = 9L)
S11 <- function(...) do.call(run_s11, modifyList(list(out = O, s9_approvals = APR, s10_approvals = APR10, expected_coverage = EXP), list(...)))
rd <- function(f) if (file_exists(path(O, f))) read_csv(path(O, f), col_types = cols(.default = "c"), na = character(), show_col_types = FALSE) else tibble()
st <- function(r, id) r$checks$status[r$checks$id == id]

# ---- baseline -------------------------------------------------------------
h_before <- frozen_hashes(O); r0 <- S11(); crit <- rd("s11_criteria.csv"); cl <- rd("s11_rule_clauses.csv"); cv <- rd("s11_cells_v1.csv")
check("T0", "Baseline fake project: all blocking verification checks PASS; approval 3 recorded in the fixture",
      isTRUE(a10$ok) && !r0$blocking_fail && all(st(r0, c("S11-G01", "S11-G02", "S11-G03", "S11-G04", "S11-G05", "S11-N01")) == "PASS"), r0$verdict)
check("T12", "Non-interference: only s11_* written; every frozen file byte-identical; manifest written",
      identical(frozen_hashes(O), h_before) && all(grepl("^s11_", path_file(setdiff(dir_ls(O), names(h_before))))) && file_exists(path(O, "s11_disclosure_manifest.csv")))
check("T8", "Outcome clauses: _PLAN.md §7 text verbatim; separate eras -> CONDITIONAL GO clause met; eligibility 7/7 -> NO-GO eligibility clause not met; decision always 'owner decision required'; no outcome chosen",
      all(cl$decision == S11_OWNER_DECISION) && r0$decision == S11_OWNER_DECISION &&
        cl$clause_met[cl$clause_text == "or the 2025 break needs separate eras"] == "yes" && cl$clause_met[cl$clause_text == "or eligibility fails"] == "no" &&
        cl$clause_met[cl$outcome == "GO"] == "owner judgment" &&
        any(cl$clause_text == "all three dimensions answerable with defensible data and documented limits") &&
        !any(grepl("^(GO|CONDITIONAL GO|NO-GO)$", unlist(r0$console))))
check("T6", "V1: the three 2026Q3 cells keep status and denominator flag, show no count (zeros never shown), carry the label; coverage identical; no row dropped",
      sum(cv$v1_treatment == S11_V1_LABEL) == 3 && all(cv$sampled_pax[cv$v1_treatment == S11_V1_LABEL] == "") && all(cv$records[cv$v1_treatment == S11_V1_LABEL] == "") &&
        nrow(cv) == nrow(cells) && all(cv$fare_status[cv$period_q == "2026Q3"] == INCOMPLETE_Q) && !any(cv$sampled_pax[cv$period_q == "2026Q3"] == "0"))
check("T5", "Coverage below 95% in the summary (8/9): criterion X05 is a blocking failure; summary itself unchanged (denominator preserved)",
      crit$class_final[crit$id == "X05"] == "Blocking failure" && grepl("coverage below 95%", crit$reason[crit$id == "X05"]))
check("T9", "Hypothesis scope H0-H4 and requirements R1-R8 complete (R8 scoped to substantive Phase 1 fare analysis); AC02-5 Satisfied only because the verified tails archive shows every required blocking check PASS",
      nrow(rd("s11_hypothesis_scope.csv")) == 5 && all(nzchar(rd("s11_hypothesis_scope.csv")$not_permitted)) && identical(rd("s11_phase1_requirements.csv")$id, paste0("R", 1:8)) &&
        grepl("substantive Phase 1", rd("s11_phase1_requirements.csv")$requirement[8]) && grepl("quality-control", rd("s11_phase1_requirements.csv")$requirement[8]) &&
        crit$class_final[crit$id == "AC02-5"] == "Satisfied" && isTRUE(tails_evidence_ok()$ok) &&
        all(crit$class_final %in% S11_CLASSES) && all(nzchar(crit$pointers)) && any(r0$checks$id == "S11-G01" & grepl("Tails", r0$checks$detail)))
EXPECTED_CLASS <- c(AC01 = "Satisfied", X01 = "Satisfied", X02 = "Satisfied", X03 = "Satisfied", X04 = "Constraint", X05 = "Satisfied", X06 = "Satisfied",
                    X07 = "Constraint", X08 = "Constraint", X09 = "Satisfied", X10 = "Satisfied", X11 = "Satisfied", X12 = "Disclosure", X13 = "Satisfied",
                    `AC02-1` = "Satisfied", `AC02-2` = "Satisfied", `AC02-3` = "Satisfied", `AC02-4` = "Satisfied", `AC02-5` = "Satisfied", `AC02-6` = "Satisfied", AC05 = "Satisfied")
check("T14", "No other criterion or classification changed (0B-S11-2): the same 21 criteria in the same order with the approved Appendix A classes; only AC02-5's pointers, disclosures and gap changed; outcome clauses unchanged",
      identical(S11_CRITERIA$id, names(EXPECTED_CLASS)) && identical(unname(S11_CRITERIA$class), unname(EXPECTED_CLASS)) &&
        all(!nzchar(S11_CRITERIA$gap)) && nrow(cl) == 6 && identical(cl$outcome, c("GO", "CONDITIONAL GO", "CONDITIONAL GO", "CONDITIONAL GO", "NO-GO", "NO-GO")))
check("T11a", "Disclosure: no RESTRICTED rendering in any S11 output or the console; report carries no decimal number",
      sum(leak_scan_files(path(O, S11_OUTPUTS), s11_tokens())$hits) == 0 && length(decimal_tokens(readLines(path(O, "s11_report.md")))) == 0)

# ---- T1: archived file changed, per stage --------------------------------
t1 <- vapply(c("S9a", "S9c", "S10", "S8"), function(sg) {
  a <- S11_STAGES$archive[S11_STAGES$stage == sg]; f <- path(a, "note.txt"); k <- readLines(f); writeLines(c(k, "x"), f)
  r <- S11(); writeLines(k, f); ev <- read_csv(path(O, "s11_failed_run/failure_evidence.csv"), show_col_types = FALSE)
  r$blocking_fail && st(r, "S11-G01") == "FAIL" && !file_exists(path(O, "s11_criteria.csv")) && any(grepl("note.txt", ev$period))
}, logical(1))
check("T1", "One byte changed in an archived file (S9a, S9c, S10, S8): G01 FAIL, fail-closed (no criteria table), failure evidence names the file", all(t1))
# ---- T2: closure record or md5 block missing; listed file absent ----------
cl1 <- S11_STAGES$closure[S11_STAGES$stage == "S9b"]; kk <- readLines(cl1)
writeLines(kk[!grepl("^```|^[0-9a-f]{32}", kk)], cl1); r2a <- S11(); writeLines(kk, cl1)
file_move(cl1, path(tmp, "c.md")); r2b <- S11(); file_move(path(tmp, "c.md"), cl1)
nf <- path(S11_STAGES$archive[S11_STAGES$stage == "S8"], "note.txt"); file_move(nf, path(tmp, "n.txt")); r2c <- S11(); file_move(path(tmp, "n.txt"), nf)
check("T2", "Missing md5 block, missing closure record, listed file absent from the archive: each G01 FAIL",
      all(c(r2a$blocking_fail, r2b$blocking_fail, r2c$blocking_fail)) && all(c(st(r2a, "S11-G01"), st(r2b, "S11-G01"), st(r2c, "S11-G01")) == "FAIL"))
# ---- T3: approvals ---------------------------------------------------------
writeLines("# d7 decision (edited)", "decisions/d7.md"); r3a <- S11(); writeLines("# d7 decision (test)", "decisions/d7.md")
k <- read_csv(path(O, "s10_verdicts.csv"), show_col_types = FALSE); wc(mutate(k, verdict = V_CON), "s10_verdicts.csv"); r3b <- S11(); wc(k, "s10_verdicts.csv")
writeLines("# d5 decision (edited)", "decisions/d5.md"); r3c <- S11(); writeLines("# d5 decision (test)", "decisions/d5.md")
check("T3", "Decision record edited after approval (S9 and S10) and an output fingerprint changed: G03 FAIL (record edits also leave decisions/ dirty: G02 FAIL)",
      r3a$blocking_fail && st(r3a, "S11-G03") == "FAIL" && r3b$blocking_fail && st(r3b, "S11-G03") == "FAIL" && r3c$blocking_fail && st(r3c, "S11-G03") == "FAIL" && st(r3a, "S11-G02") == "FAIL")
# ---- T4: consistency --------------------------------------------------------
r4a <- S11(expected_coverage = c(supported = 190L, expected = 191L))
pl <- readLines("_PLAN.md"); writeLines(pl[!grepl("AC18", pl)], "_PLAN.md"); G("commit", "-qam", "dropac18"); r4b <- S11()
writeLines(pl, "_PLAN.md"); G("commit", "-qam", "restoreac18")
check("T4", "Coverage summary different from the approved result, or the AC18 status line missing: G04 FAIL, fail-closed",
      r4a$blocking_fail && st(r4a, "S11-G04") == "FAIL" && grepl("coverage: DISAGREE", r4a$checks$detail[r4a$checks$id == "S11-G04"]) &&
        r4b$blocking_fail && grepl("ac18: DISAGREE", r4b$checks$detail[r4b$checks$id == "S11-G04"]))
# ---- T6b: V1 functions catch zeros, dropped rows and changed coverage ------
raw <- rd_chr(path(S11_STAGES$archive[S11_STAGES$stage == "S9c"], "s9c_coverage_cells.csv")); tr <- v1_cells(raw)
z <- tr; z$sampled_pax[z$v1_treatment == S11_V1_LABEL] <- "0"
dr <- tr[tr$v1_treatment != S11_V1_LABEL, ]; cg <- tr; cg$in_denominator[cg$v1_treatment == S11_V1_LABEL] <- "TRUE"
check("T6b", "V1 checks fail when zeros are shown as counts, when incomplete rows are dropped, or when the treatment changes the denominator",
      all(v1_checks(raw, tr)) && !v1_checks(raw, z)[["b_no_numeric_count"]] && !v1_checks(raw, dr)[["d_no_row_dropped"]] && !all(v1_checks(raw, dr)) &&
        !v1_checks(raw, cg)[["c_coverage_unchanged"]])
# ---- T7: pointer and class failures -----------------------------------------
cr <- S11_CRITERIA; cr$pointers[cr$id == "X01"] <- ""; cr$pointers[cr$id == "X02"] <- "decisions/nonexistent.md"; cr$class[cr$id == "X03"] <- "Fine"
writeLines("untracked", "decisions/untracked_evidence.md"); cr$pointers[cr$id == "X06"] <- "decisions/untracked_evidence.md"
c7 <- classify_criteria(cr); file_delete("decisions/untracked_evidence.md")
check("T7", "Empty pointer, non-existent pointer, untracked pointer and unknown class are blocking failures with a reason",
      all(c7$class_final[c7$id %in% c("X01", "X02", "X03", "X06")] == "Blocking failure") &&
        grepl("no pointer", c7$reason[c7$id == "X01"]) && grepl("missing", c7$reason[c7$id == "X02"]) && grepl("unknown class", c7$reason[c7$id == "X03"]) &&
        grepl("not version-controlled", c7$reason[c7$id == "X06"]))
# ---- T8b: eligibility failure ------------------------------------------------
sl <- readLines("_STATUS.md"); writeLines(sub("^\\| 3 \\| check \\| Pass", "| 3 | check | Unresolved", sl), "_STATUS.md"); G("commit", "-qam", "elig")
r8 <- S11(); c8 <- rd("s11_rule_clauses.csv"); k8 <- rd("s11_criteria.csv")
writeLines(sl, "_STATUS.md"); G("commit", "-qam", "eligback")
check("T8b", "Eligibility 6/7: NO-GO eligibility clause met; AC01 blocking; still 'owner decision required' (no outcome chosen)",
      !r8$blocking_fail && c8$clause_met[c8$clause_text == "or eligibility fails"] == "yes" && k8$class_final[k8$id == "AC01"] == "Blocking failure" &&
        all(c8$decision == S11_OWNER_DECISION))
# ---- T10: uncommitted change under decisions/ --------------------------------
writeLines("draft", "decisions/new_draft.md"); r10 <- S11(); file_delete("decisions/new_draft.md")
check("T10", "Uncommitted file under decisions/: G02 FAIL, fail-closed", r10$blocking_fail && st(r10, "S11-G02") == "FAIL" && !file_exists(path(O, "s11_criteria.csv")))
# ---- T11: leak injection ----------------------------------------------------
r11 <- S11(.test_inject_leak = TRUE); left <- path_file(dir_ls(O, regexp = "/s11_"))
check("T11", "A RESTRICTED value injected into an S11 output: blocked, all S11 outputs and the manifest removed, evidence holds names and counts only",
      r11$blocking_fail && !any(left %in% c(setdiff(S11_OUTPUTS, "s11_report.md"), "s11_disclosure_manifest.csv")) &&
        length(decimal_tokens(readLines(path(O, "s11_failed_run/failure_evidence.csv")))) == 0)
# ---- T13: tails evidence with a failed blocking check (archive consistent) ----
tf <- S11_TAILS_CHECKS; t0k <- readLines(tf); tcl <- S11_STAGES$closure[S11_STAGES$stage == "Tails"]; c0k <- readLines(tcl); tt <- read_csv(tf, col_types = cols(.default = "c"), show_col_types = FALSE)
tt$status[tt$id == "T5-I09"] <- "FAIL"; write_csv(tt, tf); write_closure("Tails"); G("commit", "-qam", "tailsfail")
r13 <- S11(); k13 <- rd("s11_criteria.csv")
writeLines(t0k, tf); writeLines(c0k, tcl); G("commit", "-qam", "tailsok")
tt2 <- tt[tt$id != "T5-N01", ]; tt2$status[tt2$id == "T5-I09"] <- "PASS"; tmpc <- path(tmp, "tc.csv"); write_csv(tt2, tmpc)
check("T13", "AC02-5 depends on verified tails evidence: a failed (or missing) required tails check makes AC02-5 a blocking failure even with a consistent archive; a changed archive without an updated md5 block blocks the run at G01",
      !r13$blocking_fail && k13$class_final[k13$id == "AC02-5"] == "Blocking failure" && grepl("tails run did not pass", k13$reason[k13$id == "AC02-5"]) &&
        !tails_evidence_ok(tmpc)$ok && !tails_evidence_ok(path(tmp, "missing.csv"))$ok &&
        { writeLines(c(t0k, "x"), tf); rr <- S11(); writeLines(t0k, tf); rr$blocking_fail && st(rr, "S11-G01") == "FAIL" })
# ---- T12b: S11 writing outside s11_* is caught --------------------------------
rT <- S11(); h1 <- frozen_hashes(O)
check("T12b", "After all defect runs, a clean run passes again and the frozen set is unchanged from the start", !rT$blocking_fail && identical(h1, h_before))
setwd(old)

out <- bind_rows(results)
print(as.data.frame(out[, c("id", "result", "scenario")]), right = FALSE)
if (any(out$result != "PASS")) print(as.data.frame(out[out$result != "PASS", c("id", "detail")]), right = FALSE)
if (!nzchar(Sys.getenv("PGH_S11_SRC"))) { dir_create("tests/phase0b"); write_csv(out, "tests/phase0b/last_s11_results.csv") }
cat(sprintf("\n%d/%d PASS\n", sum(out$result == "PASS"), nrow(out)))
if (any(out$result != "PASS")) quit(status = 1)
