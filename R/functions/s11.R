# =============================================================================
# PGH · Phase 0B S11 — 0B readiness gate (evidence verification only)
# -----------------------------------------------------------------------------
# Implements decisions/2026-12-11_s11_implementation_decisions.md C41–C52 and
# Appendices A–C. Reads committed decision records, closure records, archived
# evidence, the approval files and the outputs needed to re-verify approval
# fingerprints. Reads NO raw data or cache, recomputes NO frozen result, adds
# no threshold, and NEVER chooses the Phase 0B outcome (owner decision, C47).
# Requires: provenance.R, s5_checks.R (chk), s6_s7.R, s9.R, s10.R (approval
# and leak-scan functions, read-only).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })

S11_VERSION <- "0B-S11-2"   # -2: tails evidence stage (AC02-5 remediation), AC02-5 conditional on verified tails evidence, requirement R8
S11_OWNER_DECISION <- "owner decision required"
S11_V1_LABEL <- "not evaluated (incomplete quarter; outside the denominator; V1)"
S11_EXPECTED_COVERAGE <- c(supported = 190L, expected = 191L)     # approved S9 stage C result (C44)
S11_CLASSES <- c("Satisfied", "Constraint", "Disclosure", "Blocking failure")

# Closed stages: closure record (md5 block) and archive folder (C42)
S11_STAGES <- tribble(
  ~stage, ~closure, ~archive,
  "S6/S7", "decisions/evidence/2026-12-11_s6_s7_closure.md", "decisions/evidence/2026-12-11_s6_s7",
  "S8",    "decisions/evidence/2026-12-11_s8_closure.md",    "decisions/evidence/2026-12-11_s8",
  "S9a",   "decisions/evidence/2026-12-11_s9a_closure.md",   "decisions/evidence/2026-12-11_s9a",
  "S9b",   "decisions/evidence/2026-12-11_s9b_closure.md",   "decisions/evidence/2026-12-11_s9b",
  "S9c",   "decisions/evidence/2026-12-11_s9c_closure.md",   "decisions/evidence/2026-12-11_s9c",
  "S10",   "decisions/evidence/2026-12-11_s10_closure.md",   "decisions/evidence/2026-12-11_s10",
  "Tails", "decisions/evidence/2026-12-11_tails_review.md",   "decisions/evidence/2026-12-11_tails")
S11_S10_MD5 <- "decisions/evidence/2026-12-11_s10_archive.md5"
S11_TRACKED <- c("decisions/evidence/2026-12-11_s5_report.md", "decisions/evidence/acquisition_register.csv",
                 "decisions/evidence/2026-12-11_s1_provenance_audit.csv", "_PLAN.md", "_STATUS.md", "DATA_SOURCES.md",
                 "decisions/2026-12-11_ac02_5_tails_definitions.md", "decisions/evidence/2026-12-11_tails_review.md")
S11_TAILS_CHECKS <- "decisions/evidence/2026-12-11_tails/tails_checks.csv"
S11_TAILS_REQUIRED <- c("T5-G01", "T5-I09", "T5-I10", "T5-I11", "T5-A01", "T5-A02", "T5-N01")
# Fingerprinted outputs that must equal their archived copies (C43)
S11_FP_FILES <- tribble(
  ~file, ~archive,
  "s9a_cpi.csv", "decisions/evidence/2026-12-11_s9a", "s9a_levels.csv", "decisions/evidence/2026-12-11_s9a",
  "s9a_changes.csv", "decisions/evidence/2026-12-11_s9a", "s9a_decision.csv", "decisions/evidence/2026-12-11_s9a",
  "s9b_cells.csv", "decisions/evidence/2026-12-11_s9b", "s9b_changes.csv", "decisions/evidence/2026-12-11_s9b",
  "s9b_criteria.csv", "decisions/evidence/2026-12-11_s9b", "s9b_decision.csv", "decisions/evidence/2026-12-11_s9b",
  "s10_values.csv", "decisions/evidence/2026-12-11_s10", "s10_reference.csv", "decisions/evidence/2026-12-11_s10",
  "s10_basket.csv", "decisions/evidence/2026-12-11_s10", "s10_hrdt.csv", "decisions/evidence/2026-12-11_s10",
  "s10_verdicts.csv", "decisions/evidence/2026-12-11_s10", "s10_decision.csv", "decisions/evidence/2026-12-11_s10")

# =============================================================================
# Archive integrity (C42)
# =============================================================================
parse_md5_block <- function(lines) {
  fence <- which(grepl("^```", lines))
  if (length(fence) < 2) return(tibble(md5 = character(), file = character()))
  body <- unlist(lapply(seq(1, length(fence) - 1, by = 2), function(i) lines[(fence[i] + 1):(fence[i + 1] - 1)]))
  m <- regmatches(body, regexec("^([0-9a-f]{32})\\s+(\\S+)\\s*$", body))
  m <- m[lengths(m) == 3]
  tibble(md5 = vapply(m, `[`, "", 2), file = vapply(m, `[`, "", 3))
}
verify_archives <- function(stages = S11_STAGES, s10_md5 = S11_S10_MD5) {
  rows <- list()
  for (i in seq_len(nrow(stages))) {
    s <- stages[i, ]
    if (!file_exists(s$closure)) { rows[[length(rows) + 1]] <- tibble(stage = s$stage, file = s$closure, ok = FALSE, issue = "closure record missing"); next }
    b <- parse_md5_block(readLines(s$closure, warn = FALSE))
    if (!nrow(b)) { rows[[length(rows) + 1]] <- tibble(stage = s$stage, file = s$closure, ok = FALSE, issue = "no md5 block"); next }
    f <- path(s$archive, b$file)
    act <- ifelse(file_exists(f), vapply(f, function(x) if (file_exists(x)) prov_md5(x) else NA_character_, ""), NA_character_)
    rows[[length(rows) + 1]] <- tibble(stage = s$stage, file = as.character(f), ok = !is.na(act) & act == b$md5,
                                       issue = ifelse(is.na(act), "listed file missing from archive", ifelse(act == b$md5, "", "checksum mismatch")))
  }
  if (file_exists(s10_md5)) {
    b <- tibble(x = readLines(s10_md5, warn = FALSE)) |> tidyr::extract(x, c("md5", "file"), "^([0-9a-f]{32})\\s+(\\S+)$")
    f <- path(path_dir(s10_md5), "2026-12-11_s10", b$file)
    act <- vapply(f, function(x) if (file_exists(x)) prov_md5(x) else NA_character_, "")
    rows[[length(rows) + 1]] <- tibble(stage = "S10 (.md5)", file = as.character(f), ok = !is.na(act) & act == b$md5,
                                       issue = ifelse(is.na(act), "listed file missing", ifelse(act == b$md5, "", "checksum mismatch")))
  } else rows[[length(rows) + 1]] <- tibble(stage = "S10 (.md5)", file = s10_md5, ok = FALSE, issue = "md5 file missing")
  bind_rows(rows)
}
git_out <- function(args) suppressWarnings(system2("git", args, stdout = TRUE, stderr = TRUE))
git_tracked <- function(files) vapply(files, function(f) { r <- suppressWarnings(system2("git", c("ls-files", "--error-unmatch", shQuote(f)), stdout = FALSE, stderr = FALSE)); r == 0 }, logical(1))
git_dirty <- function(paths) { o <- git_out(c("status", "--porcelain", "--", shQuote(paths))); if (!is.null(attr(o, "status"))) return("git unavailable"); o }

# =============================================================================
# Inputs from archives (eligible contents; outcome fields only from decision files)
# =============================================================================
rd_chr <- function(f) read_csv(f, col_types = cols(.default = "c"), na = character(), show_col_types = FALSE)
eligibility_from_status <- function(status_file = "_STATUS.md") {
  l <- readLines(status_file, warn = FALSE)
  i <- grep("^## Standalone eligibility screen", l); if (!length(i)) return(tibble(check = integer(), status = character()))
  j <- grep("^## ", l); j <- j[j > i[1]]; end <- if (length(j)) j[1] - 1 else length(l)
  rows <- l[i[1]:end]; rows <- rows[grepl("^\\| [1-7] \\|", rows)]
  tibble(check = as.integer(sub("^\\| ([1-7]) \\|.*$", "\\1", rows)),
         status = trimws(vapply(strsplit(rows, "\\|"), `[`, "", 4)))
}

# V1 (C45): presentation treatment of the incomplete-quarter cells
v1_cells <- function(cells) {
  inc <- cells$fare_status == INCOMPLETE_Q
  cells |> mutate(v1_treatment = if_else(inc, S11_V1_LABEL, ""),
                  sampled_pax = if_else(inc, "", sampled_pax), records = if_else(inc, "", records),
                  sampled_pax_inscope = if_else(inc, "", sampled_pax_inscope), records_inscope = if_else(inc, "", records_inscope))
}
coverage_from_cells <- function(cells) {
  d <- cells[toupper(cells$in_denominator) == "TRUE", ]
  c(supported = sum(d$fare_status == "supported"), expected = nrow(d))
}
v1_checks <- function(raw, treated) {
  inc_raw <- raw[raw$fare_status == INCOMPLETE_Q, ]; inc_t <- treated[treated$v1_treatment == S11_V1_LABEL, ]
  n_air <- length(unique(raw$airport))
  c(a_label_on_exact_cells = nrow(inc_t) == nrow(inc_raw) && nrow(inc_raw) == n_air &&
      all(inc_raw$era == "DB1C") && length(unique(inc_raw$period_q)) == 1 &&
      identical(sort(paste(inc_t$airport, inc_t$period_q)), sort(paste(inc_raw$airport, inc_raw$period_q))),
    b_no_numeric_count = all(inc_t$sampled_pax == "" & inc_t$records == "" & inc_t$sampled_pax_inscope == "" & inc_t$records_inscope == "") &&
      all(toupper(inc_t$in_denominator) == "FALSE"),
    c_coverage_unchanged = identical(coverage_from_cells(raw), coverage_from_cells(treated)),
    d_no_row_dropped = nrow(raw) == nrow(treated))
}

# =============================================================================
# Criteria → evidence (Appendix A, C46, C51)
# =============================================================================
E <- "decisions/evidence/"
S11_CRITERIA <- tribble(
  ~id, ~criterion, ~source, ~class, ~pointers, ~disclosures, ~gap,
  "AC01", "Project authorization checks 7/7", "_PLAN.md §6; §7 NO-GO clause", "Satisfied", "_STATUS.md", "Supporting evidence kept outside the repository", "",
  "X01", "Required fields missing: none unresolved", "§7", "Satisfied", paste0(E, "2026-12-11_s5_report.md"), "", "",
  "X02", "Unexplained duplicate analytical keys: zero", "§7; D2", "Satisfied", paste0(E, "2026-12-11_s5_report.md"), "", "",
  "X03", "Missing source periods identified and labelled, never zero", "§7; D3", "Satisfied", paste0(E, "2026-12-11_s5_report.md;", E, "2026-12-11_s6_s7/s6_db1c_quarters.csv"), "DB1C 2026Q3 incomplete quarter (V1)", "",
  "X04", "Sample adequacy: >= 100 per airport-quarter; annual fallback >= 400", "§7", "Constraint", paste0(E, "2026-12-11_s9c/s9c_coverage_cells.csv;", E, "2026-12-11_s9c/s9c_annual_fallback.csv"), "BQN DB1B 2020Q2 insufficient; BQN 2020 annual fallback, almost entirely from 2020Q1", "",
  "X05", "Quarterly coverage >= 95% of expected airport-quarters", "§7; C6", "Satisfied", paste0(E, "2026-12-11_s9c/s9c_coverage_summary.csv"), "DB1C coverage labelled provisional (V_Yield)", "",
  "X06", "CPI usable for every fare quarter", "§7 (G6)", "Satisfied", paste0(E, "2026-12-11_s5_report.md;", E, "2026-12-11_s9a/s9a_cpi.csv;decisions/2026-12-11_s9_d7_decision.md"), "October 2025 CPI imputed (linear; geometric disclosed)", "",
  "X07", "Cross-era fare comparability: no continuous claim without adequate evidence", "§7; D5; AC18", "Constraint", paste0("decisions/2026-12-11_s10_d5_decision.md;", E, "2026-12-11_s10_closure.md;_PLAN.md"), "Separate fare eras; AC18 closed as not established; D5 decision record §6 limits", "",
  "X08", "DB1C fare validity (V_Yield)", "§7 screen 3; G10", "Constraint", "decisions/2026-12-10_db1c_v_yield.md", "UNRESOLVED (BTS reply pending): DB1C fares provisional and private; C18/C37", "",
  "X09", "Fare floor", "§7 screen 4; D4", "Satisfied", paste0("decisions/2026-12-11_s9_d4_decision.md;", E, "2026-12-11_s9b_closure.md"), "$25 nominal; A1 and A2 disclosed", "",
  "X10", "T-100 completeness", "D1; AM1", "Satisfied", paste0(E, "2026-12-11_s5_report.md;", E, "2026-12-11_d1_gap_assessment.md"), "Source completeness and accuracy unverified; reproducibility covers 24 of 201 months; AM1 gap months not verified absence", "",
  "X11", "Survey vs T-100 reconciliation", "D6", "Satisfied", paste0(E, "2026-12-11_s8_closure.md;", E, "2026-12-11_s8/s8_report.md"), "3 quarter flags; no era shift detected (not equivalence); SJU carrier check PARTIAL (C10); A2 passengers without nonstop service", "",
  "X12", "DB1B quarter date anchor", "D3; O1", "Disclosure", "decisions/2026-12-11_phase0b_preregistration.md", "Possible DB1B/DB1C quarter-boundary misalignment of unknown magnitude", "",
  "X13", "Provenance and custody", "S1; C24", "Satisfied", paste0(E, "acquisition_register.csv;", E, "2026-12-11_s1_provenance_audit.csv;DATA_SOURCES.md;", E, "2026-12-11_s10/s10_checks.csv"), "5 Phase 0A DB1B quarters without a recorded source fare column", "",
  "AC02-1", "AC02 check 1: field arithmetic", "AC02; C51", "Satisfied", paste0(E, "2026-12-11_s5_report.md;", E, "2026-12-10_db1c_v_yield_by_value.csv;", E, "2026-12-11_s6_s7/s7_fare_screen_tally.csv"), "", "",
  "AC02-2", "AC02 check 2: NA meaning", "AC02; C51", "Satisfied", paste0("decisions/2026-12-10_db1c_v_yield.md;", E, "2026-12-10_db1c_rule_comparison.csv;", E, "2026-12-11_s8_closure.md;", E, "2026-12-11_s6_s7_closure.md"), "", "",
  "AC02-3", "AC02 check 3: coverage", "AC02; C51", "Satisfied", paste0(E, "2026-12-11_s6_s7_closure.md;", E, "2026-12-11_s9c/s9c_coverage_summary.csv"), "", "",
  "AC02-4", "AC02 check 4: provenance", "AC02; C51", "Satisfied", paste0(E, "acquisition_register.csv;DATA_SOURCES.md;decisions/2026-12-11_phase0b_preregistration.md;decisions/2026-12-11_s8_implementation_decisions.md"), "", "",
  "AC02-5", "AC02 check 5: tails (extreme observations and concentration)", "AC02; C51; AC02-5 remediation", "Satisfied",
    paste0("decisions/2026-12-11_ac02_5_tails_definitions.md;", E, "2026-12-11_tails_review.md;", E, "2026-12-11_tails/tails_checks.csv;", E, "2026-12-11_tails/tails_upper.csv;",
           E, "2026-12-11_tails/tails_top10.csv;", E, "2026-12-11_tails/tails_origin_concentration.csv;", E, "2026-12-11_tails/tails_carrier_concentration.csv"),
    "Full-period tails diagnostic (0B-T5-1): extreme DB1B fares at SJU and island-wide (F1, Phase 1 requirement R8); extremes carry little passenger weight (F2); PSE origin and PSE/BQN carrier concentration (F4, F5; T-100 population for carriers); more DB1C origins (F6)",
    "",
  "AC02-6", "AC02 check 6: reconciliation", "AC02; C51", "Satisfied", paste0(E, "2026-12-11_s5_report.md;", E, "2026-12-11_s8_closure.md"), "BTS Data Elements totals not reproduced under any definition (descriptive only, D1-d)", "",
  "AC05", "July 2025 survey change addressed", "AC05", "Satisfied", paste0(E, "2026-12-11_s6_s7_closure.md;decisions/2026-12-11_s10_d5_decision.md"), "Presentation completed in later phases", "")

# AC02-5 (0B-S11-2): satisfied only if the archived tails run passed every blocking check,
# including the required ones; the archive itself is verified by G01 (Tails stage).
tails_evidence_ok <- function(f = S11_TAILS_CHECKS, required = S11_TAILS_REQUIRED) {
  if (!file_exists(f)) return(list(ok = FALSE, why = "archived tails check table missing"))
  t <- rd_chr(f); b <- t[toupper(t$blocking) == "TRUE", ]
  ok <- nrow(b) > 0 && all(b$status == "PASS") && all(required %in% t$id[t$status == "PASS"])
  list(ok = ok, why = if (ok) "" else "archived tails run did not pass every required blocking check")
}

# Final class (C46): a gap, a missing or untracked pointer, or an unknown class is a blocking failure.
classify_criteria <- function(crit, computed = list()) {
  crit$pointer_status <- vapply(crit$pointers, function(p) {
    f <- trimws(strsplit(p, ";", fixed = TRUE)[[1]]); f <- f[nzchar(f)]
    if (!length(f)) return("no pointer")
    miss <- f[!file_exists(f)]; if (length(miss)) return(paste("missing:", paste(miss, collapse = ", ")))
    unt <- f[!git_tracked(f)]; if (length(unt)) return(paste("not version-controlled:", paste(unt, collapse = ", ")))
    "verified"
  }, "")
  for (k in names(computed)) if (k %in% crit$id && !isTRUE(computed[[k]]$ok)) crit$gap[crit$id == k] <- computed[[k]]$why
  crit |> mutate(class_final = case_when(!class %in% S11_CLASSES ~ "Blocking failure",
                                         pointer_status != "verified" ~ "Blocking failure",
                                         nzchar(gap) ~ "Blocking failure", TRUE ~ class),
                 reason = case_when(!class %in% S11_CLASSES ~ "unknown class", pointer_status != "verified" ~ pointer_status,
                                    nzchar(gap) ~ paste("evidence gap:", gap), TRUE ~ ""))
}

# =============================================================================
# Outcome clauses (C47): facts and clauses; the outcome is never chosen
# =============================================================================
rule_clauses <- function(f) {
  tribble(
    ~outcome, ~clause_text, ~facts, ~clause_met,
    "GO", "all three dimensions answerable with defensible data and documented limits",
      glue("blocking criteria: {f$blocking}; DB1C fare validity unresolved: {f$vyield_unresolved}; separate eras required: {f$separate_eras}"), "owner judgment",
    "CONDITIONAL GO", "some airport fare series need aggregation",
      glue("airport-years on the annual fallback: {f$fallback_n}"), if (is.na(f$fallback_n)) "unverifiable" else if (f$fallback_n > 0) "yes" else "no",
    "CONDITIONAL GO", "or the 2025 break needs separate eras",
      glue("D5 rule outcome: {f$d5_outcome}"), if (f$separate_eras) "yes" else "no",
    "CONDITIONAL GO", "the core question is still answerable", "fare (DB1B era), access (T-100, both eras), seasonality: see hypothesis scope", "owner judgment",
    "NO-GO", "primary fare or access measures unreliable or unavailable",
      glue("access months complete: {f$access_complete}; DB1C fare validity unresolved: {f$vyield_unresolved}"), "owner judgment",
    "NO-GO", "or eligibility fails", glue("eligibility checks passed: {f$elig_pass}/7"), if (f$elig_pass == 7) "no" else "yes") |>
    mutate(source = "_PLAN.md §7, overall Phase 0 decision rule (verbatim)", decision = S11_OWNER_DECISION)
}

# =============================================================================
# Hypothesis scope (Appendix B) and Phase 1 requirements (Appendix C)
# =============================================================================
S11_HYPOTHESES <- tribble(
  ~hypothesis, ~permitted, ~restricted, ~not_permitted, ~disclosures,
  "H1 more expensive in real terms", "DB1B-era (2010Q1-2025Q2) real inbound fares, airport and island-wide; fixed-route comparisons within the era (AC03, AC04)", "DB1C-era fares: private diagnostics under the provisional screen", "Continuous cross-era fare series; published DB1C fare levels or changes; fare change across the 2025 break", "CPI linear (Oct 2025 imputation affects DB1C 2025Q4 only); $25 nominal floor (A1, A2); O1; BQN 2020 annual fallback",
  "H2 less accessible", "T-100 flights, seats, routes and passengers, every qualifying airport, both eras 2010-01 to 2026-09 (AC06)", "", "Survey-based passenger volumes across the 2025 break (D6: volumes from T-100)", "D1 source-completeness limit; AM1 gap months not verified absence; scheduled class F with seats only",
  "H3 depends on when someone travels", "T-100 monthly capacity seasonality, both eras; DB1B-era fare seasonality at quarterly resolution (AC07)", "DB1C scheduled-travel-month diagnostics (provisional, private)", "Cross-era fare seasonality; DB1C fare seasonality conclusions", "DB1B quarterly only; D3 reporting vs scheduled month; O1",
  "H4 island-wide hides airport deterioration", "Airport-level DB1B fares (178/179 quarterly cells; BQN 2020 annual) and airport-level T-100 access, both eras for access", "DB1C airport-level fares (provisional, private)", "Attributing PSE's D5 contradictions to a reporting-induced discontinuity; cross-era airport fare comparison", "PSE smallest discovered airport; D5 decision record §6; island-wide basket fixes origin, not destination, composition",
  "H0 not materially harder", "Evaluated within the bounds of H1-H4, dimension by dimension; mixed outcomes valid", "", "A post-2025 fare claim in either direction", "As H1-H4; no composite difficulty index (_PLAN.md §3)")
S11_REQUIREMENTS <- tribble(
  ~id, ~requirement,
  "R1", "Every fare dataset carries an era field; joining or differencing fares across eras fails in code (AC18)",
  "R2", "DB1C fare outputs are RESTRICTED by default; the release filter refuses them while V_Yield is unresolved (C18)",
  "R3", "No reader-facing statement attributes the PSE D5 contradictions to the source change",
  "R4", "Incomplete quarters (DB1C 2026Q3) are never shown as observed values or zeros (V1)",
  "R5", "Cross-era passenger volumes come from T-100 only (D6)",
  "R6", "Every published figure carries its applicable disclosures and is reproduced locally (AC08)",
  "R7", "Restricted S9 and S10 evidence stays private; any public release is audited, including the Git history",
  "R8", "No mean-based or maximum-based fare statistic in substantive Phase 1 fare analysis without a preregistered treatment of extreme fares (AC02-5 F1); diagnostic and quality-control calculations remain permissible")

# =============================================================================
# Disclosure (C49)
# =============================================================================
S11_OUTPUTS <- c("s11_checks.csv", "s11_criteria.csv", "s11_cells_v1.csv", "s11_rule_clauses.csv", "s11_hypothesis_scope.csv",
                 "s11_phase1_requirements.csv", "s11_archive_verification.csv", "s11_report.md")
S11_DISCLOSURE <- setNames(rep("eligible after review: statuses, counts, classes, pointers (leak-scanned)", length(S11_OUTPUTS)), S11_OUTPUTS)
s11_release_filter <- function(files) {
  cls <- unname(S11_DISCLOSURE[path_file(files)])
  tibble(file = files, classification = coalesce(cls, "UNKNOWN (refused)"), allowed = !is.na(cls))
}
s11_tokens <- function(s9b = "decisions/evidence/2026-12-11_s9b", s9a = "decisions/evidence/2026-12-11_s9a", s10 = "decisions/evidence/2026-12-11_s10") {
  rdn <- function(f) if (file_exists(f)) read_csv(f, show_col_types = FALSE, guess_max = 1e5) else tibble()
  b1 <- rdn(path(s9b, "s9b_cells.csv")); b2 <- rdn(path(s9b, "s9b_changes.csv")); a1 <- rdn(path(s9a, "s9a_levels.csv")); a2 <- rdn(path(s9a, "s9a_changes.csv"))
  c(restricted_tokens(s10),
    leak_tokens(c(b1$diff_rel, b2$change_base, b2$change_alt, b2$diff_pp, a2$change_linear, a2$change_geometric),
                c(b1$med_base, b1$med_alt, b1$diff_dollars, a1$med_linear, a1$med_geometric)))
}

# =============================================================================
# Runner (C50): writes and invalidates ONLY s11_* files
# =============================================================================
frozen_hashes <- function(out) {
  f <- c(dir_ls("decisions", recurse = TRUE, type = "file"), dir_ls(out, type = "file"), "R/functions/s9.R", "R/functions/s10.R")
  f <- f[file_exists(f) & !grepl("/s11_", f)]
  setNames(vapply(f, prov_md5, ""), f)
}
run_s11 <- function(out = "outputs/phase0b", s9_approvals = APPROVALS_FILE, s10_approvals = S10_APPROVAL_FILE,
                    expected_coverage = S11_EXPECTED_COVERAGE, stages = S11_STAGES, s10_md5 = S11_S10_MD5,
                    criteria = S11_CRITERIA, .test_inject_leak = FALSE) {
  dir_create(out)
  old <- dir_ls(out, regexp = "/s11_[^/]*$"); if (length(old)) { file_delete(old[!dir_exists(old)]); if (any(dir_exists(old))) dir_delete(old[dir_exists(old)]) }
  t0 <- Sys.time(); h0 <- frozen_hashes(out); ck <- list(); fails <- list()
  add <- function(x) ck[[length(ck) + 1]] <<- x
  nf <- function(id, d) if (nrow(d)) fails[[length(fails) + 1]] <<- mutate(d, across(everything(), as.character), failed_check = id, .before = 1)
  # ---- G01 archive integrity (C42)
  av <- verify_archives(stages, s10_md5)
  add(chk("S11-G01", "C42", "Every md5 listed in the S6/S7-S10 and tails closure records (and the S10 .md5 file) re-verified against the archive", TRUE, nrow(av) > 0 && all(av$ok),
          glue("{sum(av$ok)}/{nrow(av)} archived files verified; stages {paste(unique(stages$stage), collapse = ', ')}")))
  nf("S11-G01", av |> filter(!ok) |> transmute(period = file, issue))
  trk <- git_tracked(S11_TRACKED); dirty <- git_dirty(c("decisions", S11_TRACKED))
  s5 <- file_exists(S11_TRACKED[1]) && any(grepl("^## Verdict: PASS", readLines(S11_TRACKED[1], warn = FALSE)))
  add(chk("S11-G02", "C42", "S5 report, S1 register and audit, eligibility (_STATUS.md), _PLAN.md, DATA_SOURCES.md and the tails definitions and review records tracked in git; decisions/ and these files unmodified; S5 verdict PASS", TRUE,
          all(trk) && !length(dirty) && s5, glue("{sum(trk)}/{length(trk)} tracked; {length(dirty)} uncommitted changes; S5 verdict PASS: {s5}")))
  nf("S11-G02", bind_rows(tibble(period = names(trk)[!trk], issue = rep("not tracked", sum(!trk))), tibble(period = dirty, issue = rep("uncommitted change", length(dirty)))))
  # ---- G03 approval chain (C43)
  a7 <- valid_approval("d7", out, s9_approvals); a4 <- valid_approval("d4", out, s9_approvals)
  a5 <- tryCatch(valid_s10_approval(out, s10_approvals, s9_approvals), error = function(e) NULL)
  fpm <- vapply(seq_len(nrow(S11_FP_FILES)), function(i) { o <- path(out, S11_FP_FILES$file[i]); a <- path(S11_FP_FILES$archive[i], S11_FP_FILES$file[i])
    file_exists(o) && file_exists(a) && prov_md5(o) == prov_md5(a) }, logical(1))
  chain <- !is.null(a7) && !is.null(a4) && !is.null(a5) && all(fpm)
  add(chk("S11-G03", "C43", "S9 approvals 1-2 and S10 approval 1 valid; fingerprinted outputs byte-identical to their archives", TRUE, chain,
          glue("approval 1: {if (is.null(a7)) 'INVALID' else 'valid'}; approval 2: {if (is.null(a4)) 'INVALID' else 'valid'}; S10 approval: {if (is.null(a5)) 'INVALID' else 'valid'}; {sum(fpm)}/{length(fpm)} outputs equal archive")))
  nf("S11-G03", tibble(period = S11_FP_FILES$file[!fpm], issue = rep("output differs from archive", sum(!fpm))))
  if (!chain || !all(av$ok)) return(s11_finish(out, ck, fails, t0, h0))
  # ---- G04 consistency (C44)
  ar <- function(st, f) path(stages$archive[stages$stage == st], f)
  d7 <- rd_chr(ar("S9a", "s9a_decision.csv")); d4 <- rd_chr(ar("S9b", "s9b_decision.csv")); d5 <- rd_chr(ar("S10", "s10_decision.csv"))
  cs <- rd_chr(ar("S9c", "s9c_coverage_summary.csv")); cs <- cs[cs$scope == "all eras", ]
  s10ck <- rd_chr(ar("S10", "s10_checks.csv"))
  plan_ac18 <- file_exists("_PLAN.md") && any(grepl("^\\*\\*AC18 status:\\*\\* \\*\\*closed .* as \"not established\"\\*\\*", readLines("_PLAN.md", warn = FALSE)))
  cons <- c(d7 = identical(d7$rule_outcome, a7$decision), d4 = identical(d4$rule_outcome, a4$decision) && identical(d4$d7_approval_id, a7$approval_id),
            d5 = identical(d5$rule_outcome, a5$decision) && identical(d5$d7_approval_id, a7$approval_id) && identical(d5$d4_approval_id, a4$approval_id),
            coverage = nrow(cs) == 1 && as.integer(cs$supported) == expected_coverage[["supported"]] && as.integer(cs$expected_cells) == expected_coverage[["expected"]],
            s10_i09 = identical(s10ck$status[s10ck$id == "S10-I09"], "PASS"), ac18 = plan_ac18)
  add(chk("S11-G04", "C44", "Authoritative decisions agree (approvals, decision files, coverage, S10 reproduction of stage C, AC18 status)", TRUE, all(cons),
          paste(glue("{names(cons)}: {ifelse(cons, 'agree', 'DISAGREE')}"), collapse = "; ")))
  nf("S11-G04", tibble(period = names(cons)[!cons], issue = rep("disagreement", sum(!cons))))
  # ---- G05 V1 (C45)
  raw <- rd_chr(ar("S9c", "s9c_coverage_cells.csv")); cells <- v1_cells(raw); v1 <- v1_checks(raw, cells)
  cov <- coverage_from_cells(cells)
  add(chk("S11-G05", "C45 (V1)", "Incomplete-quarter cells labelled 'not evaluated', no numeric count shown, coverage and row count unchanged", TRUE, all(v1),
          paste(glue("{names(v1)}: {ifelse(v1, 'PASS', 'FAIL')}"), collapse = "; ")))
  nf("S11-G05", tibble(period = names(v1)[!v1], issue = rep("V1 check failed", sum(!v1))))
  if (s11_blocked(ck)) return(s11_finish(out, ck, fails, t0, h0))
  # ---- Criteria (C46, C51), facts and clauses (C47)
  el <- eligibility_from_status(); elig_pass <- sum(el$check %in% 1:7 & grepl("Pass", el$status) & !duplicated(el$check))
  fb <- rd_chr(ar("S9c", "s9c_annual_fallback.csv"))
  fallback_n <- if ("fallback_needed" %in% names(fb)) sum(toupper(fb$fallback_needed) == "TRUE") else NA_integer_
  vy <- any(grepl("UNRESOLVED", readLines("decisions/2026-12-10_db1c_v_yield.md", warn = FALSE)))
  computed <- list(AC01 = list(ok = elig_pass == 7, why = glue("eligibility {elig_pass}/7 passed")),
                   X05 = list(ok = cov[["supported"]] / cov[["expected"]] >= COVERAGE_TARGET && toupper(cs$meets_95) == "TRUE", why = "coverage below 95%"),
                   `AC02-5` = tails_evidence_ok())
  crit <- classify_criteria(criteria, computed)
  blocking <- sum(crit$class_final == "Blocking failure")
  facts <- list(blocking = blocking, vyield_unresolved = vy, separate_eras = identical(d5$rule_outcome, "not_established"), d5_outcome = d5$rule_outcome,
                fallback_n = fallback_n, access_complete = any(grepl("S5-T01 .*PASS .*201/201", readLines(S11_TRACKED[1], warn = FALSE))), elig_pass = elig_pass)
  cl <- rule_clauses(facts)
  add(chk("S11-C01", "C46", "Criteria classified; every pointer verified; gaps listed", FALSE, NA,
          paste(glue("{S11_CLASSES}: {as.integer(table(factor(crit$class_final, levels = S11_CLASSES)))}"), collapse = "; ")))
  add(chk("S11-C02", "C47", "Outcome clauses from _PLAN.md §7 (no outcome chosen)", FALSE, NA,
          glue("clauses met: {paste(unique(cl$outcome[cl$clause_met == 'yes']), collapse = ', ')}; favourable recommendation supportable: {if (blocking == 0) 'yes' else glue('no ({blocking} blocking criteria)')}; decision: {S11_OWNER_DECISION}")))
  # ---- Outputs
  write_csv(av, path(out, "s11_archive_verification.csv")); write_csv(cells, path(out, "s11_cells_v1.csv"), na = "")
  write_csv(crit, path(out, "s11_criteria.csv")); write_csv(cl, path(out, "s11_rule_clauses.csv"))
  write_csv(S11_HYPOTHESES, path(out, "s11_hypothesis_scope.csv")); write_csv(S11_REQUIREMENTS, path(out, "s11_phase1_requirements.csv"))
  if (.test_inject_leak) { tk <- s11_tokens(); write_csv(tibble(x = tk[1]), path(out, "s11_rule_clauses.csv"), append = TRUE) }
  s11_finish(out, ck, fails, t0, h0, crit = crit, cl = cl, cov = cov, el = elig_pass)
}
s11_blocked <- function(ck) any(vapply(ck, function(x) isTRUE(x$blocking) && x$status == "FAIL", logical(1)))
s11_report <- function(res, verdict, crit, cl, cov, el, t0) {
  c("# PGH · Phase 0B S11 — readiness gate (evidence verification)", "",
    glue("Generated {format(Sys.time(), '%Y-%m-%d %H:%M %Z')} by R/09_phase0b_s11.R ({S11_VERSION}; {round(as.numeric(difftime(Sys.time(), t0, units = 'secs')))} s)."),
    "Criteria: `decisions/2026-12-11_s11_implementation_decisions.md` C41–C52, Appendices A–C; `_PLAN.md` §7 (verbatim rule).", "",
    "**This gate verifies evidence and applies no new threshold. It does not choose the Phase 0B outcome: GO, CONDITIONAL GO or NO-GO is the owner's decision.** ",
    "No raw data was read and no frozen result was recomputed. `V_Yield` UNRESOLVED; fare eras separate (D5; AC18 closed as not established).", "",
    if (!is.null(crit)) c(glue("## Coverage (S9 stage C, unchanged): {cov[['supported']]}/{cov[['expected']]} expected airport-quarters supported; eligibility {el}/7"), "",
      "## Criteria (C46)", "", "| ID | Criterion | Class | Reason / disclosures |", "|---|---|---|---|",
      glue("| {crit$id} | {crit$criterion} | {crit$class_final} | {ifelse(nzchar(crit$reason), crit$reason, crit$disclosures)} |"), "",
      "## Outcome clauses (C47, `_PLAN.md` §7 verbatim)", "", "| Outcome | Clause | Facts | Met |", "|---|---|---|---|",
      glue("| {cl$outcome} | {cl$clause_text} | {cl$facts} | {cl$clause_met} |"), "", glue("**Decision: {S11_OWNER_DECISION}.**"), ""),
    glue("## Run verdict: {verdict}"), "", "| ID | Decision | Check | Blocking | Status | Detail |", "|---|---|---|---|---|---|",
    glue("| {res$id} | {res$decision} | {res$check} | {ifelse(res$blocking, 'yes', 'no')} | {res$status} | {gsub('\\\\|', '/', res$detail)} |"))
}
s11_finish <- function(out, ck, fails, t0, h0, crit = NULL, cl = NULL, cov = NULL, el = NULL) {
  tok <- tryCatch(s11_tokens(), error = function(e) character())
  scan <- function(con) bind_rows(leak_scan_files(path(out, S11_OUTPUTS), tok), tibble(file = "<console>", hits = length(leak_scan_text(con, tok))))
  h1 <- frozen_hashes(out); same <- identical(h0, h1)
  ck[[length(ck) + 1]] <- chk("S11-N01", "C50", "Frozen code, approvals, evidence and outputs byte-identical before and after the run; only s11_* written", TRUE, same,
                              glue("{length(h1)} files compared"))
  if (!same) fails[[length(fails) + 1]] <- tibble(failed_check = "S11-N01", period = setdiff(union(names(h0), names(h1)), names(h0)[h0 == h1[names(h0)]]), issue = "changed")
  res <- bind_rows(ck); bf <- filter(res, blocking, status == "FAIL")
  verdict <- if (nrow(bf)) "BLOCKED — blocking verification checks not passed (fail-closed)" else "COMPLETED — all blocking verification checks passed"
  if (nrow(bf)) { crit <- NULL; cl <- NULL; for (f in setdiff(S11_OUTPUTS, c("s11_checks.csv", "s11_report.md", "s11_archive_verification.csv"))) if (file_exists(path(out, f))) file_delete(path(out, f)) }
  write_csv(res, path(out, "s11_checks.csv")); writeLines(s11_report(res, verdict, crit, cl, cov, el, t0), path(out, "s11_report.md"))
  console <- c(capture.output(print(as.data.frame(res[, c("id", "status", "check")]), right = FALSE)), "", verdict, if (!is.null(cl)) glue("Decision: {S11_OWNER_DECISION}"))
  s <- scan(console)
  if (sum(s$hits) > 0) {
    for (f in c(S11_OUTPUTS, "s11_disclosure_manifest.csv")) if (file_exists(path(out, f))) file_delete(path(out, f))
    fd <- path(out, "s11_failed_run"); dir_create(fd)
    write_csv(mutate(s, file = path_file(file), failed_check = "S11-L01", .before = 1), path(fd, "failure_evidence.csv"))
    v <- "BLOCKED — restricted-value leak detected (C49): all S11 outputs removed"
    writeLines(c("# PGH · Phase 0B S11 — BLOCKED", "", v), path(out, "s11_report.md"))
    return(list(checks = res, blocking_fail = TRUE, verdict = v, console = v))
  }
  if (length(fails)) { fd <- path(out, "s11_failed_run"); dir_create(fd); write_csv(bind_rows(fails), path(fd, "failure_evidence.csv")) }
  if (!nrow(bf)) write_csv(tibble(file = names(S11_DISCLOSURE), classification = unname(S11_DISCLOSURE),
                                  rule = "C49: leak-scanned against archived S9/S10 RESTRICTED values; public release audited incl. Git history"),
                           path(out, "s11_disclosure_manifest.csv"))
  list(checks = res, blocking_fail = nrow(bf) > 0, verdict = verdict, console = console,
       criteria = crit, clauses = cl, decision = if (!nrow(bf)) S11_OWNER_DECISION else NA_character_)
}
