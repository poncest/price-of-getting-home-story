# =============================================================================
# PGH · Phase 0B S10 — D5 series-break evaluation (falsification screen)
# -----------------------------------------------------------------------------
# Implements decisions/2026-12-11_phase0b_preregistration.md D5 (with ground rules
# 4, 5 and 7, D3, C4) under decisions/2026-12-11_s10_implementation_decisions.md
# C29–C40. Reuses the frozen S9 / S6-S7 functions (screen_rule, rule_cells,
# island_cells, s9_inputs, valid_approval, cpi_lookup) without modifying them.
#
#   Statistics (per unit: every T-100-discovered airport + island-wide):
#     S-a  2024Q3 (DB1B) -> 2025Q3 (DB1C), same quarter one year apart
#     S-b  2025Q2 (DB1B) -> 2025Q3 (DB1C), Q2 -> Q3 step
#     S-c  fixed-basket Q2 -> Q3 step (Q3 records reweighted to Q2 origin shares)
#   References (DB1B only): primary (shock comparisons excluded) and all periods.
#
# D5 is a FALSIFICATION SCREEN. It cannot establish equivalence. Whatever the
# result, fare eras stay separate while V_Yield is UNRESOLVED (no continuous
# cross-era series; AC18). Every DB1C figure is a provisional diagnostic.
# Outputs with fare levels, changes, reference values, HRDT or basket shares
# are RESTRICTED (C18, C37). Eligible-after-review outputs are leak-scanned.
# Requires: provenance.R, cpi.R, acquire_0b.R, s5_checks.R, s6_s7.R,
#           wquantile.R, s9.R, config_phase0b.R.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })

S10_VERSION        <- "0B-S10-2"   # -2: S10-I14 fail-closed on unexpected undefined statistics (owner qualification to C34d)
S10_MIN_REF        <- 8L          # D5: fewer than 8 eligible reference pairs = insufficient reference
S10_NEAR           <- 1e-9        # C31: near-boundary FLAG only; never changes a verdict
S10_WEIGHT_TOL     <- 1e-9        # C32(e): weight-conservation check
S10_APPROVAL_FILE  <- "decisions/evidence/s10_approval.csv"
S10_S9C_ARCHIVE    <- "decisions/evidence/2026-12-11_s9c"
S10_S9C_FILES      <- c("s9c_coverage_cells.csv", "s9c_coverage_summary.csv", "s9c_annual_fallback.csv", "s9c_status_changes.csv")
ISLAND             <- "ISLAND-WIDE"
STATS              <- c("S-a", "S-b", "S-c")
STAT_LABELS        <- c("S-a" = "same quarter one year apart (2024Q3 -> 2025Q3)",
                        "S-b" = "Q2 -> Q3 step (2025Q2 -> 2025Q3)",
                        "S-c" = "fixed-basket Q2 -> Q3 step (2025Q2 -> 2025Q3)")
# Ground rule 5: shock periods fixed from event dates (first, last quarter).
SHOCK_PERIODS      <- list(maria = c("2017Q3", "2018Q2"), covid = c("2020Q2", "2021Q2"))
# D5 as written: years excluded from the primary references (cross-check only, C34b).
D5_PRIMARY_EXCLUDED_YEARS <- c(2017L, 2018L, 2020L, 2021L)
D5_REF_YEARS       <- list("S-a" = 2011:2024, "S-b" = 2010:2024, "S-c" = 2010:2024)
D5_TARGETS         <- tibble(statistic = STATS, p1 = c("2024Q3", "2025Q2", "2025Q2"), p2 = "2025Q3", era1 = "DB1B", era2 = "DB1C")
# C33: reconciliation expectation ONLY. Never used in the analytical path (units come from discover_airports()).
S10_RECON_AIRPORTS <- c("BQN", "PSE", "SJU")

V_C4  <- "not established (C4)"
V_INS <- "not established (insufficient reference)"
V_NC  <- "not contradicted"
V_SEN <- "sensitive to shock inclusion"
V_CON <- "contradicted under both references"
D5_VERDICTS  <- c(V_C4, V_INS, V_NC, V_SEN, V_CON)
OVERALL_NC   <- "comparability not contradicted"
OVERALL_NE   <- "comparability not established"
OUTCOME_TOKEN <- c("comparability not contradicted" = "not_contradicted", "comparability not established" = "not_established")

# =============================================================================
# Reference and target pairs (C34)
# =============================================================================
in_shock <- function(period_q) {
  qi <- q_parse(period_q)
  Reduce(`|`, lapply(SHOCK_PERIODS, function(s) qi >= q_parse(s[1]) & qi <= q_parse(s[2])))
}
s10_pair_spec <- function() {
  refs <- bind_rows(lapply(STATS, function(s) {
    y <- D5_REF_YEARS[[s]]
    if (s == "S-a") tibble(statistic = s, year = y, p1 = paste0(y - 1L, "Q3"), p2 = paste0(y, "Q3"))
    else            tibble(statistic = s, year = y, p1 = paste0(y, "Q2"),      p2 = paste0(y, "Q3"))
  })) |> mutate(role = "reference", era1 = "DB1B", era2 = "DB1B")
  tg <- D5_TARGETS |> mutate(role = "target", year = as.integer(substr(p2, 1, 4)))
  bind_rows(tg, refs) |>
    mutate(shock = in_shock(p1) | in_shock(p2), primary = role == "reference" & !shock) |>
    select(statistic, role, year, era1, p1, era2, p2, shock, primary)
}
# C34(b): the date-based shock rule must reproduce D5's written year lists.
shock_lists_match <- function(spec = s10_pair_spec()) {
  all(vapply(STATS, function(s) {
    r <- spec[spec$role == "reference" & spec$statistic == s, ]
    identical(sort(as.integer(r$year[r$shock])), D5_PRIMARY_EXCLUDED_YEARS)
  }, logical(1)))
}

# =============================================================================
# Origin attachment (C32a): screen_rule() keeps no origin. Re-apply the same
# screens, assert the result is row-for-row identical to screen_rule()$kept,
# then attach Origin. Any difference stops the run (never silently diverge).
# =============================================================================
s10_kept_origin <- function(od, qualifying, rule, cpi, scr) {
  s2 <- od |> filter(OriginState %in% MAINLAND, DestState == "PR", Dest %in% qualifying, !is.na(Passengers), Passengers > 0)
  s3 <- s2 |> filter(valid_flag)
  cq <- unname(cpi$q[s3$period_q])
  keep <- switch(rule,
    nominal25 = !is.na(s3$fare) & s3$fare >= D4_FLOOR,
    a1        = !is.na(s3$fare) & s3$fare >= D4_FLOOR * cq / cpi$base,
    stop("S10: unknown primary floor rule", call. = FALSE))
  k <- s3[keep, , drop = FALSE]
  kp <- scr$kept
  same <- nrow(k) == nrow(kp) && identical(k$era, kp$era) && identical(k$period_q, kp$period_q) &&
    identical(k$Dest, kp$airport) && identical(as.numeric(k$Passengers), as.numeric(kp$Passengers)) && identical(k$fare, kp$fare)
  if (!same) stop("S10: origin attachment does not reproduce screen_rule() row for row", call. = FALSE)
  kp$Origin <- k$Origin
  kp
}

# =============================================================================
# Fixed basket (C32). r1 = first-quarter records, r2 = second-quarter records;
# each with Origin, Passengers, fare_real. Pure function.
# =============================================================================
fixed_basket <- function(r1, r2) {
  tot1 <- sum(r1$Passengers); tot2 <- sum(r2$Passengers)
  miss <- sum(is.na(r1$Origin)) + sum(is.na(r2$Origin))
  a <- r1[!is.na(r1$Origin), , drop = FALSE]; b <- r2[!is.na(r2$Origin), , drop = FALSE]
  o1 <- tapply(a$Passengers, a$Origin, sum); o2 <- tapply(b$Passengers, b$Origin, sum)
  basket <- sort(intersect(names(o1), names(o2)))
  base <- list(basket_origins = length(basket), origins_q1_only = length(setdiff(names(o1), basket)),
               origins_q2_only = length(setdiff(names(o2), basket)), missing_origin_records = miss)
  if (!length(basket) || tot1 <= 0 || tot2 <= 0)
    return(c(base, list(m1 = NA_real_, m2 = NA_real_, value = NA_real_,
                        excluded_share_q1 = if (tot1 > 0) 1 else NA_real_, excluded_share_q2 = if (tot2 > 0) 1 else NA_real_,
                        weight_share_max_err = NA_real_, weight_total_rel_err = NA_real_)))
  s1 <- o1[basket] / sum(o1[basket]); s2 <- o2[basket] / sum(o2[basket])
  a <- a[a$Origin %in% basket, , drop = FALSE]; b <- b[b$Origin %in% basket, , drop = FALSE]
  w2 <- b$Passengers * unname(s1[b$Origin] / s2[b$Origin])     # passengers x (Q2 share / Q3 share)
  m1 <- wmedian(a$fare_real, a$Passengers)                      # Q2 basket records, own weights
  m2 <- wmedian(b$fare_real, w2)                                # ONE median of the reweighted Q3 record-level distribution
  rs <- tapply(w2, b$Origin, sum) / sum(w2)
  c(base, list(m1 = m1, m2 = m2, value = m2 / m1 - 1,
               excluded_share_q1 = 1 - sum(o1[basket]) / tot1, excluded_share_q2 = 1 - sum(o2[basket]) / tot2,
               weight_share_max_err = max(abs(rs[basket] - s1[basket])),
               weight_total_rel_err = abs(sum(w2) - sum(b$Passengers)) / sum(b$Passengers)))
}

# =============================================================================
# Evaluation of every pair for every unit (C30, C32, C34, C35)
# =============================================================================
# cells: airport (incl. ISLAND-WIDE), era, period_q, in_denominator, fare_status, median_real
# kept:  era, period_q, airport, Passengers, fare, fare_real, Origin
s10_evaluate <- function(units, cells, kept, spec = s10_pair_spec()) {
  cells <- cells |> mutate(supported = in_denominator %in% TRUE & fare_status == "supported")
  sup <- function(u, era, p) { r <- cells[cells$airport == u & cells$era == era & cells$period_q == p, ]; nrow(r) == 1 && isTRUE(r$supported) }
  med <- function(u, era, p) { r <- cells[cells$airport == u & cells$era == era & cells$period_q == p, ]; if (nrow(r) == 1) r$median_real else NA_real_ }
  recs <- function(u, era, p) { k <- kept[kept$era == era & kept$period_q == p, , drop = FALSE]; if (u == ISLAND) k else k[k$airport == u, , drop = FALSE] }
  rows <- list(); bsk <- list()
  for (u in units) for (i in seq_len(nrow(spec))) {
    s <- spec[i, ]
    s1 <- sup(u, s$era1, s$p1); s2 <- sup(u, s$era2, s$p2)
    m1 <- NA_real_; m2 <- NA_real_; v <- NA_real_; reason <- ""
    if (!s1 || !s2) reason <- paste("quarter not supported:", paste(c(if (!s1) s$p1, if (!s2) s$p2), collapse = ", "))
    else if (s$statistic == "S-c") {
      fb <- fixed_basket(recs(u, s$era1, s$p1), recs(u, s$era2, s$p2))
      m1 <- fb$m1; m2 <- fb$m2; v <- fb$value
      bsk[[length(bsk) + 1]] <- as_tibble(c(list(unit = u, role = s$role, year = s$year, p1 = s$p1, p2 = s$p2), fb[setdiff(names(fb), c("m1", "m2", "value"))]))
      if (fb$basket_origins == 0) reason <- "empty basket"
    } else { m1 <- med(u, s$era1, s$p1); m2 <- med(u, s$era2, s$p2); v <- m2 / m1 - 1 }
    if (reason == "" && !is.finite(v)) reason <- "undefined statistic"
    rows[[length(rows) + 1]] <- tibble(unit = u, statistic = s$statistic, role = s$role, year = s$year, era1 = s$era1, p1 = s$p1,
                                       era2 = s$era2, p2 = s$p2, shock = s$shock, primary = s$primary,
                                       supported_q1 = s1, supported_q2 = s2, m1 = m1, m2 = m2, value = v,
                                       eligible = reason == "", reason = reason)
  }
  list(pairs = bind_rows(rows), basket = bind_rows(bsk))
}

# Owner qualification to C34(d) (PGH_06): only a legitimately undefined statistic
# (a quarter not supported, or an empty fixed basket) may be excluded. A
# non-finite statistic for a pair whose quarters are both supported is an
# unexpected computational or data-integrity failure: the run fails closed.
undefined_failures <- function(pairs) pairs[pairs$reason == "undefined statistic", c("unit", "statistic", "role", "p1", "p2")]

# D5 verdict for one statistic and unit (C31, C35). Order: C4, then rows 1-4.
d5_verdict <- function(v, ref_primary, ref_all, c4 = FALSE) {
  if (isTRUE(c4) || length(v) != 1 || !is.finite(v)) return(V_C4)
  if (length(ref_primary) < S10_MIN_REF || length(ref_all) < S10_MIN_REF) return(V_INS)
  if (v >= min(ref_primary) && v <= max(ref_primary)) return(V_NC)
  if (v >= min(ref_all) && v <= max(ref_all)) return(V_SEN)
  V_CON
}
near_boundary <- function(v, ref_primary, ref_all) {
  b <- c(range(ref_primary), range(ref_all)); b <- b[is.finite(b)]
  is.finite(v) && length(b) > 0 && any(abs(v - b) <= S10_NEAR)
}
hrdt <- function(ref) {
  if (!length(ref)) return(c(n = 0, median = NA_real_, hrdt_up = NA_real_, hrdt_down = NA_real_))
  md <- stats::median(ref)                                     # ordinary median of the n reference values (C36)
  c(n = length(ref), median = md, hrdt_up = max(ref) - md, hrdt_down = md - min(ref))
}

s10_verdicts <- function(units, pairs) {
  vt <- list(); ht <- list(); nest <- list()
  for (u in units) for (s in STATS) {
    p <- pairs[pairs$unit == u & pairs$statistic == s, ]
    tg <- p[p$role == "target", ]
    rf <- p[p$role == "reference" & p$eligible, ]
    rp <- rf$value[rf$primary]; ra <- rf$value
    kp <- paste(rf$p1[rf$primary], rf$p2[rf$primary]); ka <- paste(rf$p1, rf$p2)
    nest[[length(nest) + 1]] <- tibble(unit = u, statistic = s, primary_subset = all(kp %in% ka),
      inside_implies_all = !(length(rp) && length(ra)) || (min(ra) <= min(rp) && max(ra) >= max(rp)))
    c4 <- nrow(tg) != 1 || !isTRUE(tg$eligible)
    v <- if (nrow(tg) == 1) tg$value else NA_real_
    vt[[length(vt) + 1]] <- tibble(unit = u, statistic = s, n_primary = length(rp), n_all = length(ra),
      n_primary_nominal = sum(p$role == "reference" & p$primary), n_all_nominal = sum(p$role == "reference"),
      verdict = d5_verdict(v, rp, ra, c4), near_boundary = !c4 && near_boundary(v, rp, ra),
      c4_reason = if (c4) { if (nrow(tg) == 1 && nzchar(tg$reason)) tg$reason else "target statistic undefined" } else "")
    for (ref in c("primary", "all periods")) {
      h <- hrdt(if (ref == "primary") rp else ra)
      ht[[length(ht) + 1]] <- tibble(unit = u, statistic = s, reference = ref, n = h[["n"]], ref_median = h[["median"]],
        hrdt_up = h[["hrdt_up"]], hrdt_down = h[["hrdt_down"]], target_value = if (c4) NA_real_ else v,
        label = "historical-range detection threshold (conditional on the median-change assumption)")
    }
  }
  list(verdicts = bind_rows(vt), hrdt = bind_rows(ht), nesting = bind_rows(nest))
}

# Overall D5 verdict (C35): favourable ONLY if the table has exactly one row per
# unit x statistic and every row is "not contradicted". Anything else, incl. a
# missing, duplicated, unexpected or NA row, is "not established".
d5_overall <- function(verdicts, units) {
  exp <- expand_grid(unit = units, statistic = STATS)
  ok <- length(units) > 0 && nrow(verdicts) == nrow(exp) &&
    !anyDuplicated(verdicts[, c("unit", "statistic")]) &&
    nrow(inner_join(exp, verdicts, by = c("unit", "statistic"))) == nrow(exp) &&
    !anyNA(verdicts$verdict) && all(verdicts$verdict == V_NC)
  if (ok) OVERALL_NC else OVERALL_NE
}

# =============================================================================
# Disclosure (C18, C37)
# =============================================================================
S10_DISCLOSURE <- c(
  s10_values.csv         = "RESTRICTED: target medians and changes (DB1C provisional; V_Yield unresolved)",
  s10_reference.csv      = "RESTRICTED: reference medians and changes (DB1B)",
  s10_basket.csv         = "RESTRICTED: fixed-basket passenger shares and weight checks",
  s10_hrdt.csv           = "RESTRICTED: reference ranges and HRDT (reveal changes)",
  s10_verdicts.csv       = "eligible after review: verdicts, reference counts and flags (leak-scanned)",
  s10_decision.csv       = "eligible after review: overall verdict and counts (leak-scanned)",
  s10_reconciliation.csv = "eligible after review: unit reconciliation (leak-scanned)",
  s10_checks.csv         = "eligible after review: check table (leak-scanned)",
  s10_report.md          = "eligible after review: report (leak-scanned)")
S10_RESULTS   <- c("s10_values.csv", "s10_reference.csv", "s10_basket.csv", "s10_hrdt.csv", "s10_verdicts.csv", "s10_decision.csv")
S10_ELIGIBLE  <- names(S10_DISCLOSURE)[startsWith(S10_DISCLOSURE, "eligible")]
S10_RESTRICTED <- names(S10_DISCLOSURE)[startsWith(S10_DISCLOSURE, "RESTRICTED")]

s10_release_filter <- function(files) {
  cls <- unname(S10_DISCLOSURE[path_file(files)])
  tibble(file = files, classification = coalesce(cls, "UNKNOWN (refused)"),
         allowed = !is.na(cls) & startsWith(cls, "eligible after review"))
}
# Renderings of restricted values (C37c): proportions 2-6 decimals, percent 1-4
# decimals, dollars 1-3 decimals; absolute values (sign-agnostic). Whole numbers
# are not scanned (they collide with counts): a stated limit.
leak_tokens <- function(props = numeric(), dollars = numeric()) {
  p <- abs(props[is.finite(props)]); d <- abs(dollars[is.finite(dollars)])
  tok <- c(unlist(lapply(2:6, function(k) sprintf(paste0("%.", k, "f"), p))),
           unlist(lapply(1:4, function(k) sprintf(paste0("%.", k, "f"), 100 * p))),
           unlist(lapply(1:3, function(k) sprintf(paste0("%.", k, "f"), d))))
  tok <- unique(tok)
  tok[!grepl("^[0.]+$", tok)]
}
decimal_tokens <- function(text) unique(unlist(regmatches(text, gregexpr("(?<![0-9.])[0-9]+\\.[0-9]+(?![0-9]|\\.[0-9])", text, perl = TRUE))))
leak_scan_text <- function(text, tokens) intersect(decimal_tokens(paste(text, collapse = "\n")), tokens)
leak_scan_files <- function(files, tokens) {
  files <- files[file_exists(files)]
  tibble(file = as.character(files), hits = vapply(files, function(f) length(leak_scan_text(readLines(f, warn = FALSE), tokens)), integer(1)))
}
restricted_tokens <- function(out) {
  rd <- function(f) if (file_exists(path(out, f))) read_csv(path(out, f), show_col_types = FALSE, guess_max = 1e5) else tibble()
  v <- rd("s10_values.csv"); r <- rd("s10_reference.csv"); h <- rd("s10_hrdt.csv"); b <- rd("s10_basket.csv")
  props <- c(v$value, r$value, h$ref_median, h$hrdt_up, h$hrdt_down, h$target_value, b$excluded_share_q1, b$excluded_share_q2)
  leak_tokens(props, c(v$m1, v$m2, r$m1, r$m2))
}
# Error messages printed by the runner (C37d): decimal numbers replaced.
redact_numbers <- function(x) gsub("-?[0-9]+\\.[0-9]+", "<number redacted>", x, perl = TRUE)

# =============================================================================
# Approval 3 (C38)
# =============================================================================
S10_APPROVAL_COLS <- c("approval_id", "stage", "decision", "rule_outcome", "results_fingerprint", "decision_record",
                       "decision_record_md5", "s9_d7_approval_id", "s9_d7_fingerprint", "s9_d4_approval_id", "s9_d4_fingerprint",
                       "approved_at", "approved_by")
s10_fingerprint <- function(out) {
  f <- path(out, S10_RESULTS)
  if (!all(file_exists(f))) return(NA_character_)
  tf <- tempfile(); on.exit(unlink(tf)); writeLines(paste(path_file(f), prov_md5(f)), tf); prov_md5(tf)
}
read_s10_approvals <- function(f = S10_APPROVAL_FILE) {
  if (!file_exists(f)) return(as_tibble(setNames(replicate(length(S10_APPROVAL_COLS), character(), simplify = FALSE), S10_APPROVAL_COLS)))
  read_csv(f, col_types = cols(.default = "c"), na = character(), show_col_types = FALSE)
}
# Owner action. Refuses anything but the C35 rule outcome, a missing or leaking
# decision record, or an S10 run not built on the current valid approvals 1 and 2.
approve_s10 <- function(decision, record, out = "outputs/phase0b", approvals_file = S10_APPROVAL_FILE,
                        s9_approvals_file = APPROVALS_FILE, now = Sys.time()) {
  fp <- s10_fingerprint(out)
  if (is.na(fp)) return(list(ok = FALSE, msg = "REFUSED: S10 results not found (run S10 first)"))
  dec <- read_csv(path(out, "s10_decision.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)
  if (!identical(decision, dec$rule_outcome))
    return(list(ok = FALSE, msg = glue("REFUSED: the preregistered rule gives '{dec$rule_outcome}', not '{decision}'")))
  if (!file_exists(record)) return(list(ok = FALSE, msg = glue("REFUSED: decision record {record} not found")))
  hits <- leak_scan_text(readLines(record, warn = FALSE), restricted_tokens(out))
  if (length(hits)) return(list(ok = FALSE, msg = glue("REFUSED: the decision record contains {length(hits)} rendering(s) of RESTRICTED values (C37e); quote verdicts and counts only")))
  a7 <- valid_approval("d7", out, s9_approvals_file); a4 <- valid_approval("d4", out, s9_approvals_file)
  if (is.null(a7) || is.null(a4)) return(list(ok = FALSE, msg = "REFUSED: S9 approvals 1 and 2 are not both valid"))
  if (!identical(dec$d7_approval_id, a7$approval_id) || !identical(dec$d4_approval_id, a4$approval_id))
    return(list(ok = FALSE, msg = "REFUSED: the S10 run was not built on the current S9 approvals"))
  ap <- read_s10_approvals(approvals_file)
  row <- tibble(approval_id = as.character(nrow(ap) + 1L), stage = "d5", decision, rule_outcome = dec$rule_outcome,
                results_fingerprint = fp, decision_record = as.character(record), decision_record_md5 = prov_md5(record),
                s9_d7_approval_id = a7$approval_id, s9_d7_fingerprint = a7$results_fingerprint,
                s9_d4_approval_id = a4$approval_id, s9_d4_fingerprint = a4$results_fingerprint,
                approved_at = prov_stamp(now), approved_by = "owner")
  dir_create(path_dir(approvals_file))
  if (!file_exists(approvals_file)) write_csv(row, approvals_file, na = "") else {
    before <- readLines(approvals_file); write_csv(row, approvals_file, append = TRUE, na = "")
    if (!identical(readLines(approvals_file)[seq_along(before)], before)) stop("S10 approvals append-only guard failed", call. = FALSE)
  }
  list(ok = TRUE, msg = glue("approved d5 = {decision} (S10 approval {row$approval_id})"), row = row)
}
# Valid approval 3 = latest row whose fingerprint matches the CURRENT S10 results,
# whose decision record is unchanged, and whose S9 approvals are still valid.
valid_s10_approval <- function(out, approvals_file = S10_APPROVAL_FILE, s9_approvals_file = APPROVALS_FILE) {
  ap <- read_s10_approvals(approvals_file); if (!nrow(ap)) return(NULL)
  a <- ap[nrow(ap), ]
  if (!identical(s10_fingerprint(out), a$results_fingerprint)) return(NULL)
  if (!file_exists(a$decision_record) || prov_md5(a$decision_record) != a$decision_record_md5) return(NULL)
  a7 <- valid_approval("d7", out, s9_approvals_file); a4 <- valid_approval("d4", out, s9_approvals_file)
  if (is.null(a7) || is.null(a4) || a7$approval_id != a$s9_d7_approval_id || a4$approval_id != a$s9_d4_approval_id) return(NULL)
  a
}

# =============================================================================
# Runner (C39): fail-closed; writes and invalidates ONLY s10_* files
# =============================================================================
s10_start <- function(out) {
  dir_create(out)
  st <- dir_ls(out, regexp = "/s10_[^/]*$", recurse = FALSE)
  if (length(st)) { file_delete(st[!dir_exists(st)]); if (any(dir_exists(st))) dir_delete(st[dir_exists(st)]) }
  e <- new.env(); e$checks <- list(); e$failed <- list(); e$t0 <- Sys.time()
  e$add <- function(x) e$checks[[length(e$checks) + 1]] <- x
  e$note_fail <- function(id, d) if (nrow(d)) e$failed[[length(e$failed) + 1]] <- mutate(d, across(everything(), as.character), failed_check = id, .before = 1)
  # S9 input checks reported under S10 ids (same checks, same rules)
  e$add_input <- function(x) { x$id <- sub("^S9-", "S10-", x$id); e$add(x) }
  e$note_input <- function(id, d) e$note_fail(sub("^S9-", "S10-", id), d)
  e
}
s10_blocked <- function(e) any(vapply(e$checks, function(x) isTRUE(x$blocking) && x$status == "FAIL", logical(1)))

s10_report_lines <- function(res, verdict, vt = NULL, overall = NULL, recon = NULL, e, verify_raw_zips) {
  secs <- round(as.numeric(difftime(Sys.time(), e$t0, units = "secs")))
  c("# PGH · Phase 0B S10 — D5 series-break evaluation", "",
    glue("Generated {format(Sys.time(), '%Y-%m-%d %H:%M %Z')} by R/08_phase0b_s10.R ({S10_VERSION}; {secs} s; raw zips re-hashed: {verify_raw_zips})."),
    "Criteria: `decisions/2026-12-11_phase0b_preregistration.md` D5 (ground rules 4, 5 and 7; D3; C4); `decisions/2026-12-11_s10_implementation_decisions.md` C29–C40.", "",
    "**FALSIFICATION SCREEN, PROVISIONAL DIAGNOSTIC.** D5 can show that the 2025 change is unusual relative to history; it cannot establish equivalence. ",
    "DB1C figures use the provisional `V_Yield == \"0\"` screen (`V_Yield` UNRESOLVED). Whatever the verdict, fare eras stay separate: no continuous cross-era series (AC18). ",
    "No substantive H0–H4 statement. This report carries verdicts and counts only; values are in RESTRICTED files (C18, C37).", "",
    "**Disclosures.** (1) O1: the DB1B quarter date anchor is uncertain, so DB1B and DB1C quarter boundaries may be misaligned by an unknown amount; this bears directly on the 2025Q2 -> 2025Q3 step. ",
    "(2) The island-wide fixed basket fixes mainland-origin composition only; Puerto Rico destination composition is not fixed (C32g). ",
    "(3) HRDT is a historical-range detection threshold, conditional on the 2025 change equalling the median historical change; it is not a statistical test (C36). ",
    "(4) The range rule is inclusive with no tolerance; values within the near-boundary flag distance of a bound are flagged, verdicts unchanged (C31).", "",
    if (!is.null(recon)) c("## Units (C33)", "", glue("Discovered from T-100: {paste(recon$units_discovered, collapse = ', ')} plus {ISLAND}. ",
                                                       "Reconciliation expectation: {paste(recon$units_expected, collapse = ', ')} plus {ISLAND}; {recon$verdict_rows} verdict rows ({recon$verdict_rows_expected} expected). ",
                                                       "{if (recon$matches) 'Matches.' else 'DIFFERS: evaluated on the discovered set.'}"), ""),
    if (!is.null(vt)) c("## Verdicts (D5)", "", "| Unit | Statistic | Eligible primary | Eligible all periods | Verdict | Near boundary | C4 reason |", "|---|---|---|---|---|---|---|",
                        glue("| {vt$unit} | {vt$statistic} | {vt$n_primary} of {vt$n_primary_nominal} | {vt$n_all} of {vt$n_all_nominal} | {vt$verdict} | {ifelse(vt$near_boundary, 'FLAG', '')} | {vt$c4_reason} |"), "",
                        glue("**Overall D5 verdict: {overall}.** Rule outcome for approval 3: `{OUTCOME_TOKEN[[overall]]}`. Consequence: fare eras stay separate"),
                        if (overall == OVERALL_NE) "; AC18 closed as \"not established\"." else "; AC18 can reopen only after BTS clarifies `V_Yield`, an equivalence criterion is preregistered and the owner decides.", ""),
    glue("## Run verdict: {verdict}"), "",
    "| ID | Decision | Check | Blocking | Status | Detail |", "|---|---|---|---|---|---|",
    glue("| {res$id} | {res$decision} | {res$check} | {ifelse(res$blocking, 'yes', 'no')} | {res$status} | {gsub('\\\\|', '/', res$detail)} |"))
}
s10_console <- function(res, verdict, overall = NULL)
  c(capture.output(print(as.data.frame(res[, c("id", "status", "check")]), right = FALSE)), "", verdict,
    if (!is.null(overall)) glue("Overall D5 verdict: {overall}"))

s10_finish <- function(e, out, verify_raw_zips, vt = NULL, overall = NULL, recon = NULL, tokens = character()) {
  res <- bind_rows(e$checks); bf <- filter(res, blocking, status == "FAIL")
  verdict <- if (nrow(bf)) "BLOCKED — blocking checks not passed (fail-closed: no verdict)" else "COMPLETED — all blocking checks passed"
  if (nrow(bf)) {                                           # fail-closed: no result tables, no manifest
    for (f in c(S10_RESULTS, "s10_reconciliation.csv")) if (file_exists(path(out, f))) file_delete(path(out, f))
    fd <- path(out, "s10_failed_run"); dir_create(fd)
    write_csv(if (length(e$failed)) bind_rows(e$failed) else tibble(failed_check = bf$id, period = "", issue = bf$detail), path(fd, "failure_evidence.csv"))
    vt <- NULL; overall <- NULL
  }
  write_csv(res, path(out, "s10_checks.csv"))
  writeLines(s10_report_lines(res, verdict, vt, overall, recon, e, verify_raw_zips), path(out, "s10_report.md"))
  console <- s10_console(res, verdict, overall)
  if (!nrow(bf) && length(tokens)) {                        # C37(c) leak scan, blocking
    scan <- function() bind_rows(leak_scan_files(path(out, S10_ELIGIBLE), tokens), tibble(file = "<console>", hits = length(leak_scan_text(console, tokens))))
    s <- scan()
    e$add(chk("S10-L01", "C18 / C37", "No rendering of a RESTRICTED value in any eligible output or the console", TRUE, sum(s$hits) == 0,
              glue("{nrow(s)} targets scanned; {sum(s$hits)} hits")))
    res <- bind_rows(e$checks); bf <- filter(res, blocking, status == "FAIL")
    if (!nrow(bf)) {
      write_csv(res, path(out, "s10_checks.csv"))
      writeLines(s10_report_lines(res, verdict, vt, overall, recon, e, verify_raw_zips), path(out, "s10_report.md"))
      console <- s10_console(res, verdict, overall)
      s <- scan()
    }
    if (sum(s$hits) > 0 || nrow(bf)) {                      # leak: remove every S10 output, keep file names and hit counts only
      for (f in c(names(S10_DISCLOSURE), "s10_disclosure_manifest.csv")) if (file_exists(path(out, f))) file_delete(path(out, f))
      fd <- path(out, "s10_failed_run"); dir_create(fd)
      write_csv(mutate(s, file = path_file(file), failed_check = "S10-L01", .before = 1), path(fd, "failure_evidence.csv"))
      verdict <- "BLOCKED — restricted-value leak detected (C37): all S10 outputs removed"
      writeLines(c("# PGH · Phase 0B S10 — BLOCKED", "", verdict, "", "See s10_failed_run/failure_evidence.csv (file names and hit counts only)."), path(out, "s10_report.md"))
      return(list(checks = res, blocking_fail = TRUE, verdict = verdict, console = c(verdict)))
    }
  }
  if (!nrow(bf)) write_csv(tibble(file = names(S10_DISCLOSURE), classification = unname(S10_DISCLOSURE),
                                  rule = "C18/C37: RESTRICTED files private, never published while V_Yield is unresolved; eligible files leak-scanned; public release audited incl. Git history"),
                           path(out, "s10_disclosure_manifest.csv"))
  list(checks = res, blocking_fail = nrow(bf) > 0, verdict = verdict, console = console, overall = overall)
}

run_s10 <- function(out = "outputs/phase0b", read_fun = read_cache, t100_dir = "data/raw/t100", reg_file = REGISTER_FILE,
                    db1b_prov_file = DB1B_PROV_FILE, db1c_prov_file = DB1C_PROV_FILE, verify_raw_zips = FALSE,
                    approvals_file = APPROVALS_FILE, s9c_archive = S10_S9C_ARCHIVE, .test_inject_leak = FALSE) {
  e <- s10_start(out)
  # ---- G01: approval chain (C24, C39) -------------------------------------
  a7 <- valid_approval("d7", out, approvals_file); a4 <- valid_approval("d4", out, approvals_file)
  b_dec <- path(out, "s9b_decision.csv")
  chain <- !is.null(a7) && !is.null(a4) && file_exists(b_dec) &&
    identical(read_csv(b_dec, col_types = cols(.default = "c"), show_col_types = FALSE)$d7_approval_id, a7$approval_id)
  e$add(chk("S10-G01", "C24 / C39 gate", "Valid S9 approvals 1 (D7) and 2 (D4); D4 built on the current D7 approval", TRUE, chain,
            if (chain) glue("approval {a7$approval_id}: CPI {a7$decision}; approval {a4$approval_id}: floor {a4$decision}") else "missing, stale or broken S9 approval chain"))
  if (!chain) { e$note_fail("S10-G01", tibble(period = "S9 approvals", issue = "no valid approval chain")); return(s10_finish(e, out, verify_raw_zips)) }
  # ---- G02: S9 stage C outputs identical to the archived evidence ----------
  g2 <- vapply(S10_S9C_FILES, function(f) file_exists(path(out, f)) && file_exists(path(s9c_archive, f)) &&
                 prov_md5(path(out, f)) == prov_md5(path(s9c_archive, f)), logical(1))
  e$add(chk("S10-G02", "C6 / C39 gate", "S9 stage C outputs byte-identical to the archived stage C evidence", TRUE, all(g2),
            if (all(g2)) glue("{length(g2)}/{length(g2)} files identical") else paste(names(g2)[!g2], collapse = ", ")))
  if (!all(g2)) { e$note_fail("S10-G02", tibble(period = names(g2)[!g2], issue = "missing or differs from archive")); return(s10_finish(e, out, verify_raw_zips)) }
  # ---- Shared inputs (custody, completeness, CPI; S9 rules) ----------------
  inp <- s9_inputs(read_fun, t100_dir, reg_file, db1b_prov_file, db1c_prov_file, verify_raw_zips, e$add_input, e$note_input)
  if (s10_blocked(e)) return(s10_finish(e, out, verify_raw_zips))
  cpi <- cpi_lookup(inp$cm, a7$decision); rule <- a4$decision; qual <- inp$disc$qualifying
  scr <- screen_rule(inp$od, qual, rule, cpi)
  kept <- tryCatch(s10_kept_origin(inp$od, qual, rule, cpi, scr), error = function(err) NULL)
  e$add(chk("S10-I10", "C32a", "Origin attached to exactly the screen_rule() records (row-for-row identity)", TRUE, !is.null(kept),
            if (is.null(kept)) "screen re-application differs from screen_rule()" else glue("{nrow(scr$kept)} records")))
  if (is.null(kept)) return(s10_finish(e, out, verify_raw_zips))
  cells_air <- rule_cells(scr, inp$grid, inp$eq, inp$src, RULES[[rule]])
  cells_isl <- island_cells(scr, inp$eq, inp$src)
  # ---- I09: recomputed statuses reproduce S9 stage C -----------------------
  s9c <- read_csv(path(out, "s9c_coverage_cells.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)
  key <- c("airport", "era", "period_q")
  cmp <- full_join(cells_air |> transmute(airport, era, period_q, st_new = fare_status, den_new = as.character(in_denominator), pax_new = sampled_pax),
                   s9c |> transmute(airport, era, period_q, st_old = fare_status, den_old = in_denominator, pax_old = as.numeric(sampled_pax)), by = key) |>
    mutate(fare_q = !(st_old %in% INCOMPLETE_Q),
           same = !is.na(st_new) & !is.na(st_old) & st_new == st_old & toupper(den_new) == toupper(den_old) &
             (!fare_q | (!is.na(pax_new) & !is.na(pax_old) & pax_new == pax_old)),
           same = coalesce(same, FALSE))
  e$add(chk("S10-I09", "C6 / C39", "Recomputed airport-cell statuses, denominator flags and sampled passengers reproduce S9 stage C (fare quarters; incomplete quarters on status only, V1)", TRUE,
            all(cmp$same), glue("{sum(cmp$same)}/{nrow(cmp)} cells reproduce")))
  if (!all(cmp$same)) { e$note_fail("S10-I09", cmp |> filter(!same) |> transmute(period = paste(airport, era, period_q), issue = "differs from s9c")); return(s10_finish(e, out, verify_raw_zips)) }
  # ---- Units and references -----------------------------------------------
  units <- c(qual, ISLAND)
  spec <- s10_pair_spec()
  e$add(chk("S10-I11", "D5 / ground rule 5 (C34b)", "Date-based shock exclusion reproduces D5's primary-reference year lists", TRUE, shock_lists_match(spec),
            glue("excluded years {paste(D5_PRIMARY_EXCLUDED_YEARS, collapse = ', ')} for every statistic")))
  if (s10_blocked(e)) return(s10_finish(e, out, verify_raw_zips))
  cells <- bind_rows(select(cells_air, airport, era, period_q, in_denominator, fare_status, median_real),
                     select(cells_isl, airport, era, period_q, in_denominator, fare_status, median_real))
  ev <- s10_evaluate(units, cells, kept, spec)
  vr <- s10_verdicts(units, ev$pairs)
  nest_ok <- all(vr$nesting$primary_subset) && all(vr$nesting$inside_implies_all)
  e$add(chk("S10-I12", "D5 (C34c)", "Primary reference is a subset of the all-periods reference for every unit and statistic", TRUE, nest_ok,
            glue("{sum(vr$nesting$primary_subset & vr$nesting$inside_implies_all)}/{nrow(vr$nesting)} unit-statistics")))
  wc <- ev$basket |> filter(basket_origins > 0)
  wc_ok <- all(wc$weight_share_max_err <= S10_WEIGHT_TOL) && all(wc$weight_total_rel_err <= S10_WEIGHT_TOL)
  e$add(chk("S10-I13", "D5 S-c (C32e)", "Fixed-basket weights reproduce Q2 origin shares and conserve the Q3 basket total", TRUE, wc_ok,
            glue("{nrow(wc)} computed baskets checked")))
  uf <- undefined_failures(ev$pairs)
  e$add(chk("S10-I14", "C34d (owner qualification)", "No undefined statistic where both quarters are supported (only unsupported quarters or an empty basket may be excluded)", TRUE,
            nrow(uf) == 0, glue("{nrow(uf)} unexpected undefined statistics")))
  if (nrow(uf)) e$note_fail("S10-I14", uf |> transmute(period = paste(unit, statistic, role, p1, p2), issue = "undefined statistic with both quarters supported"))
  if (s10_blocked(e)) return(s10_finish(e, out, verify_raw_zips))
  # ---- Reconciliation (non-blocking, C33) ----------------------------------
  recon <- list(units_discovered = qual, units_expected = S10_RECON_AIRPORTS, verdict_rows = nrow(vr$verdicts),
                verdict_rows_expected = 3L * (length(S10_RECON_AIRPORTS) + 1L),
                matches = identical(sort(qual), sort(S10_RECON_AIRPORTS)) && nrow(vr$verdicts) == 3L * (length(S10_RECON_AIRPORTS) + 1L))
  e$add(chk("S10-R01", "C33 reconciliation", "Discovered units and verdict count against the reconciliation expectation", FALSE, recon$matches,
            glue("discovered {paste(qual, collapse = ', ')} + {ISLAND}; {recon$verdict_rows} verdict rows; {if (recon$matches) 'matches' else 'DIFFERS (evaluated on the discovered set)'}")))
  inel <- ev$pairs |> filter(role == "reference", !eligible)
  e$add(chk("S10-R02", "D5 (C34d)", "Reference pairs not eligible (listed in s10_reference.csv with reasons; never imputed)", FALSE, NA,
            glue("{nrow(inel)} of {sum(ev$pairs$role == 'reference')} unit-pairs; {sum(inel$reason == 'empty basket')} empty baskets; {sum(inel$reason == 'undefined statistic')} undefined")))
  overall <- d5_overall(vr$verdicts, units)
  vc <- table(factor(vr$verdicts$verdict, levels = D5_VERDICTS))
  e$add(chk("S10-D01", "D5 verdicts", "Verdicts by type across units and statistics", FALSE, NA,
            paste(glue("{names(vc)}: {as.integer(vc)}"), collapse = "; ")))
  e$add(chk("S10-D02", "D5 overall (C35)", "Overall verdict by the preregistered rule", FALSE, NA,
            glue("{overall}; near-boundary flags {sum(vr$verdicts$near_boundary)}")))
  if (.test_inject_leak) e$checks[[length(e$checks)]]$detail <- paste(e$checks[[length(e$checks)]]$detail, sprintf("%.4f", ev$pairs$value[which(is.finite(ev$pairs$value))[1]]))
  # ---- Outputs --------------------------------------------------------------
  tg <- ev$pairs |> filter(role == "target")
  write_csv(tg |> select(unit, statistic, era1, p1, era2, p2, supported_q1, supported_q2, m1, m2, value, eligible, reason), path(out, "s10_values.csv"))
  write_csv(ev$pairs |> filter(role == "reference") |> select(unit, statistic, year, p1, p2, shock, primary, supported_q1, supported_q2, m1, m2, value, eligible, reason),
            path(out, "s10_reference.csv"))
  write_csv(if (nrow(ev$basket)) ev$basket else tibble(unit = character()), path(out, "s10_basket.csv"))
  write_csv(vr$hrdt, path(out, "s10_hrdt.csv"))
  write_csv(vr$verdicts, path(out, "s10_verdicts.csv"))
  write_csv(tibble(overall_verdict = overall, rule_outcome = OUTCOME_TOKEN[[overall]], units = paste(units, collapse = ", "),
                   verdict_rows = nrow(vr$verdicts), n_not_contradicted = sum(vr$verdicts$verdict == V_NC),
                   n_sensitive_to_shock = sum(vr$verdicts$verdict == V_SEN), n_contradicted_both = sum(vr$verdicts$verdict == V_CON),
                   n_insufficient_reference = sum(vr$verdicts$verdict == V_INS), n_not_established_c4 = sum(vr$verdicts$verdict == V_C4),
                   near_boundary_flags = sum(vr$verdicts$near_boundary),
                   cpi_method = a7$decision, d7_approval_id = a7$approval_id, primary_floor = rule, d4_approval_id = a4$approval_id,
                   consequence = if (overall == OVERALL_NE) "separate fare eras; AC18 closed as not established" else "separate fare eras while V_Yield is unresolved; AC18 reopens only after BTS clarification, a preregistered equivalence criterion and an owner decision",
                   v_yield = "UNRESOLVED: no DB1C fare conclusion, no continuous cross-era series"),
            path(out, "s10_decision.csv"))
  write_csv(tibble(unit = units, discovered = TRUE, in_reconciliation_expectation = units %in% c(S10_RECON_AIRPORTS, ISLAND)) |>
              bind_rows(tibble(unit = setdiff(S10_RECON_AIRPORTS, qual), discovered = FALSE, in_reconciliation_expectation = TRUE)),
            path(out, "s10_reconciliation.csv"))
  s10_finish(e, out, verify_raw_zips, vr$verdicts, overall, recon, restricted_tokens(out))
}
