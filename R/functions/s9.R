# =============================================================================
# PGH · Phase 0B S9 — CPI and fare-floor sensitivities (D7 -> D4 -> C6)
# -----------------------------------------------------------------------------
# Implements decisions/2026-12-11_phase0b_preregistration.md rule 7, D7, D4, C6
# with decisions/2026-12-11_s9_implementation_decisions.md C18–C28.
#
#   Stage A (D7): October 2025 CPI, linear vs geometric (log-linear) interpolation.
#   Stage B (D4): $25 nominal (baseline) vs A1 ($25 in 2024 dollars) vs A2 (> $0).
#                 A1 ALONE decides the primary floor; A2 is descriptive.
#   Stage C (C6): coverage and annual fallback recomputed under the approved floor.
#
# Stage B needs an owner approval of stage A, stage C an approval of stage B
# (append-only approvals file, tied to result fingerprints; C24).
# Every DB1C figure is a PROVISIONAL diagnostic (V_Yield UNRESOLVED). Outputs
# containing fare levels or differences are RESTRICTED (C18): private evidence,
# never published while V_Yield is unresolved.
# Requires: provenance.R, acquire_0b.R, s5_checks.R, s6_s7.R, cpi.R, wquantile.R.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })

S9_VERSION      <- "0B-S9-3"   # -3: report criteria line cites C18–C28 (documentation fix only); -2: island-wide D7 unit (C25), tolerance reporting (C27), D7 error-check gate (C28)
S9_SEED         <- 20261211L
S9_REPS         <- 1000L
CPI_BASE_YEAR   <- 2024
D4_FLOOR        <- 25            # USD; baseline nominal; A1 = 25 in 2024 dollars
D4_MAT_LEVEL    <- 0.01          # 1% of a cell median (D4c)
D4_MAT_CHANGE   <- 0.01          # 1 percentage point (D4c)
D7_MAT_DOLLARS  <- 1             # $1 real fare (D7)
D7_MAT_CHANGE   <- 0.01          # 1 percentage point (D7)
MAT_TOL         <- 1e-9          # floating-point guard ONLY (a value that is 0.01 in exact arithmetic is not lost to rounding error); disclosed
APPROVALS_FILE  <- "decisions/evidence/s9_stage_approvals.csv"
RULES           <- c(nominal25 = "$25 nominal (baseline)", a1 = "A1: $25 in 2024 dollars", a2 = "A2: fare > $0 (descriptive)")

# =============================================================================
# CPI (D7)
# =============================================================================
# Linear = process_cpi() UNCHANGED (0A-5): stats::approx over calendar dates,
#   i.e. time-weighted (Oct 2025 = Sep + (Nov - Sep) x 30/61), the current method.
# Geometric = log-linear interpolation over MONTH INDEX on the same imputed
#   months; for a single missing month this is exactly sqrt(previous x next),
#   the BLS geometric-mean guidance named in D7.
cpi_methods <- function(raw_cpi, start = as.Date("2010-01-01"), base_year = CPI_BASE_YEAR) {
  lin <- process_cpi(raw_cpi, start, base_year)
  m <- lin$monthly
  pub <- !m$imputed
  mi <- seq_len(nrow(m))                                     # month index, not days
  geo <- exp(stats::approx(mi[pub], log(m$cpi[pub]), mi, rule = 1)$y)
  m$cpi_linear <- m$cpi; m$cpi_geometric <- ifelse(m$imputed, geo, m$cpi)
  qtr <- function(v) m |> mutate(v = v) |> group_by(Year = year, Quarter = quarter) |>
    summarise(n = sum(!is.na(v)), cpi_q = if (n == 3) mean(v) else NA_real_, imputed = any(imputed), .groups = "drop")
  ql <- qtr(m$cpi_linear); qg <- qtr(m$cpi_geometric)
  q <- ql |> transmute(Year, Quarter, q = q_index(Year, Quarter), period_q = q_label(q), months = n,
                       cpi_q_linear = cpi_q, cpi_q_geometric = qg$cpi_q, imputed)
  list(monthly = m, q = q,
       base = c(linear = mean(m$cpi_linear[m$year == base_year]), geometric = mean(m$cpi_geometric[m$year == base_year])),
       imputed_months = format(m$date[m$imputed], "%Y-%m"))
}
cpi_lookup <- function(cm, method) {
  v <- if (method == "linear") cm$q$cpi_q_linear else cm$q$cpi_q_geometric
  list(q = setNames(v, cm$q$period_q), base = unname(cm$base[method]))
}

# =============================================================================
# Screens per floor rule (era validity as §7; floor per D4)
# =============================================================================
# od: era, period_q, Origin, Dest, OriginState, DestState, Passengers, fare, valid_flag
screen_rule <- function(od, qualifying, rule, cpi) {
  s2 <- od |> filter(OriginState %in% MAINLAND, DestState == "PR", Dest %in% qualifying, !is.na(Passengers), Passengers > 0)
  s3 <- s2 |> filter(valid_flag)
  cq <- unname(cpi$q[s3$period_q])
  if (anyNA(cq)) stop("CPI quarter missing for: ", paste(unique(s3$period_q[is.na(cq)]), collapse = ", "), call. = FALSE)
  keep <- switch(rule,
    nominal25 = !is.na(s3$fare) & s3$fare >= D4_FLOOR,
    a1        = !is.na(s3$fare) & s3$fare >= D4_FLOOR * cq / cpi$base,
    a2        = !is.na(s3$fare) & s3$fare > 0,
    stop("unknown rule ", rule))
  k <- s3[keep, , drop = FALSE]
  list(kept = k |> transmute(era, period_q, airport = Dest, Passengers, fare,
                             fare_real = fare * cpi$base / unname(cpi$q[period_q])),
       inscope = s2 |> transmute(era, period_q, airport = Dest, Passengers))
}
a1_floor <- function(cpi, period_q) D4_FLOOR * unname(cpi$q[period_q]) / cpi$base

# Cell statuses (S7 fare_cells, unchanged) + passenger-weighted median real fare
# for supported cells only (C26: unsupported medians are never used).
rule_cells <- function(scr, grid, eq, src, rule_label) {
  cells <- fare_cells(grid, eq, scr, src, rule_label)
  med <- scr$kept |> group_by(era, period_q, airport) |>
    summarise(median_real = wmedian(fare_real, Passengers), .groups = "drop")
  cells |> left_join(med, by = c("era", "period_q", "airport")) |>
    mutate(median_real = if_else(fare_status == "supported", median_real, NA_real_))
}

# =============================================================================
# Change pairs (C26) and comparisons
# =============================================================================
change_pairs <- function(eq) {
  fq <- eq |> filter(era == "DB1B" | db1c_quarter_class %in% c("complete", "missing source data"))
  bind_rows(lapply(split(fq, fq$era), function(e) {
    qs <- e$q
    bind_rows(tibble(era = e$era[1], q1 = qs, q2 = qs + 1L, type = "consecutive"),
              tibble(era = e$era[1], q1 = qs, q2 = qs + 4L, type = "same quarter, one year apart")) |>
      filter(q2 %in% qs)
  })) |> mutate(p1 = q_label(q1), p2 = q_label(q2))
}
rule_changes <- function(cells, pairs) {
  m <- cells |> filter(in_denominator %in% TRUE, fare_status == "supported") |> select(airport, era, period_q, median_real)
  pairs |> inner_join(m, by = c(era = "era", p1 = "period_q"), relationship = "many-to-many") |> rename(m1 = median_real) |>
    inner_join(m, by = c("airport", "era", p2 = "period_q")) |> rename(m2 = median_real) |>
    mutate(change = m2 / m1 - 1)
}

# =============================================================================
# Bootstrap (C22, C23)
# =============================================================================
seed_for <- function(key) {
  h <- 0
  for (b in utf8ToInt(key)) h <- (h * 31 + b) %% 2147483647
  as.integer((S9_SEED + h) %% 2147483647)
}
with_stream <- function(key, expr) {
  had <- exists(".Random.seed", envir = globalenv()); old <- if (had) get(".Random.seed", envir = globalenv())
  oldkind <- RNGkind()
  on.exit({ do.call(RNGkind, as.list(oldkind)); if (had) assign(".Random.seed", old, envir = globalenv()) else rm(".Random.seed", envir = globalenv()) })
  RNGkind("Mersenne-Twister", "Inversion", "Rejection"); set.seed(seed_for(key))
  force(expr)
}
# Replicates are generated one at a time inside the cell's stream (never stored as
# a reps x n matrix: DB1C cells reach ~500,000 records). Replicate r draws
# sample.int(n, n, replace = TRUE) from the cell's stream: equal probability,
# no weights in the draw; weights applied once, at the weighted median.
boot_run <- function(x, w, key, reps = S9_REPS, impl = c("optimized", "reference")) {
  impl <- match.arg(impl); n <- length(x)
  if (impl == "optimized") { o <- order(x); xs <- x[o]; ws <- w[o] }
  with_stream(key, vapply(seq_len(reps), function(r) {
    idx <- sample.int(n, n, replace = TRUE)
    if (impl == "optimized") wmedian_sorted(xs, ws * tabulate(idx, n)[o]) else wquantile(x[idx], w[idx], 0.5)
  }, numeric(1)))
}
# Test helper only (small n): the same draws boot_run uses, one row per replicate.
boot_draws <- function(n, key, reps = S9_REPS) with_stream(key, t(vapply(seq_len(reps), function(r) sample.int(n, n, replace = TRUE), integer(n))))
cell_key <- function(airport, era, period_q, rule) paste(airport, era, period_q, rule, sep = "|")

# Percentile interval of the baseline change for one pair (C19), replicate-paired.
change_interval <- function(kept, airport, era, p1, p2, rule = "nominal25", reps = S9_REPS) {
  rec <- function(p) kept[kept$airport == airport & kept$era == era & kept$period_q == p, ]
  a <- rec(p1); b <- rec(p2)
  ma <- boot_run(a$fare_real, a$Passengers, cell_key(airport, era, p1, rule), reps)
  mb <- boot_run(b$fare_real, b$Passengers, cell_key(airport, era, p2, rule), reps)
  stats::quantile(mb / ma - 1, c(0.025, 0.975), type = 7, names = FALSE)
}

# =============================================================================
# D4 comparison of one alternative against the baseline
# =============================================================================
# Materiality comparison with the floating-point guard (C27). MAT_TOL is in the SAME units
# as the threshold: dollars for D7 levels; fractional proportions for D4 levels
# (0.01 = 1%) and for all changes (0.01 = 1 percentage point). Used ONLY at these
# materiality boundaries: never for reversals, status, coverage or S8 fences.
ge <- function(x, thr) !is.na(x) & abs(x) >= thr - MAT_TOL
tol_dep <- function(x, thr) !is.na(x) & abs(x) >= thr - MAT_TOL & abs(x) < thr   # classification depends on the guard
compare_rule <- function(base_cells, alt_cells, base_kept, pairs, alt, interval_fun = change_interval) {
  key <- c("airport", "era", "period_q")
  cc <- base_cells |> filter(in_denominator %in% TRUE) |> select(all_of(key), status_base = fare_status, med_base = median_real, pax_base = sampled_pax) |>
    inner_join(alt_cells |> filter(in_denominator %in% TRUE) |> select(all_of(key), status_alt = fare_status, med_alt = median_real, pax_alt = sampled_pax), by = key) |>
    mutate(rule = alt, status_change = status_base != status_alt,
           both_supported = status_base == "supported" & status_alt == "supported",
           diff_dollars = if_else(both_supported, med_alt - med_base, NA_real_),
           diff_rel = if_else(both_supported, med_alt / med_base - 1, NA_real_),
           level_material = ge(diff_rel, D4_MAT_LEVEL), level_tolerance_dependent = tol_dep(diff_rel, D4_MAT_LEVEL))
  cb <- rule_changes(base_cells, pairs); ca <- rule_changes(alt_cells, pairs)
  ch <- cb |> select(airport, era, p1, p2, type, change_base = change) |>
    inner_join(ca |> select(airport, era, p1, p2, change_alt = change), by = c("airport", "era", "p1", "p2")) |>
    mutate(rule = alt, diff_pp = change_alt - change_base,
           sign_relation = case_when(change_base == 0 ~ "baseline zero (never a reversal)",
                                     change_alt == 0 ~ "neutralization",
                                     sign(change_base) != sign(change_alt) ~ "opposite signs (candidate reversal)",
                                     abs(change_alt) < abs(change_base) ~ "attenuation",
                                     TRUE ~ "same sign"),
           change_material = ge(diff_pp, D4_MAT_CHANGE), change_tolerance_dependent = tol_dep(diff_pp, D4_MAT_CHANGE),
           ci_low = NA_real_, ci_high = NA_real_)
  cand <- which(ch$sign_relation == "opposite signs (candidate reversal)")
  for (i in cand) { ci <- interval_fun(base_kept, ch$airport[i], ch$era[i], ch$p1[i], ch$p2[i]); ch$ci_low[i] <- ci[1]; ch$ci_high[i] <- ci[2] }
  ch <- ch |> mutate(reversal = sign_relation == "opposite signs (candidate reversal)" & !is.na(ci_low) & (ci_low > 0 | ci_high < 0))
  crit <- tibble(rule = alt,
                 a_status_changes = sum(cc$status_change), b_reversals = sum(ch$reversal),
                 c_level = sum(cc$level_material), c_change = sum(ch$change_material),
                 neutralizations = sum(ch$sign_relation == "neutralization"),
                 tolerance_dependent = sum(cc$level_tolerance_dependent) + sum(ch$change_tolerance_dependent),
                 cells_compared = sum(cc$both_supported), pairs_compared = nrow(ch),
                 max_abs_diff_dollars = suppressWarnings(max(abs(cc$diff_dollars), na.rm = TRUE)),
                 median_abs_diff_dollars = median(abs(cc$diff_dollars), na.rm = TRUE),
                 max_abs_diff_pct = suppressWarnings(100 * max(abs(cc$diff_rel), na.rm = TRUE)),
                 median_abs_diff_pct = 100 * median(abs(cc$diff_rel), na.rm = TRUE),
                 max_abs_diff_pp = suppressWarnings(100 * max(abs(ch$diff_pp), na.rm = TRUE))) |>
    mutate(material = a_status_changes > 0 | b_reversals > 0 | c_level > 0 | c_change > 0)
  list(cells = cc, changes = ch, criteria = crit)
}
d4_decision <- function(crit) {
  a1 <- crit[crit$rule == "a1", ]
  tibble(rule_outcome = if (isTRUE(a1$material)) "a1" else "nominal25",
         basis = if (isTRUE(a1$material)) glue("A1 practically material: (a) {a1$a_status_changes} status changes; (b) {a1$b_reversals} reversals; (c) {a1$c_level} cell levels >= 1%, {a1$c_change} changes >= 1 pp")
                 else "A1 not practically material on (a), (b) or (c): $25 nominal stays primary; A1 disclosed",
         a2_note = "A2 is descriptive only and never decides the primary floor (D4)")
}

# Island-wide pooled unit (all qualifying airports), the existing D5/H4 unit (C25).
# Same status rule as an airport cell: source complete, >= 100 sampled passengers.
island_cells <- function(scr, eq, src, min_pax = MIN_PAX_QUARTER) {
  fq <- eq |> filter(era == "DB1B" | db1c_quarter_class %in% c("complete", "missing source data"))
  agg <- scr$kept |> group_by(era, period_q) |>
    summarise(records = n(), sampled_pax = sum(Passengers), median_real = wmedian(fare_real, Passengers), .groups = "drop")
  fq |> select(era, period_q) |> left_join(select(src, era, period_q, source_ok), by = c("era", "period_q")) |>
    left_join(agg, by = c("era", "period_q")) |>
    mutate(airport = "ISLAND-WIDE", in_denominator = TRUE, records = coalesce(records, 0L), sampled_pax = coalesce(sampled_pax, 0),
           fare_status = case_when(!coalesce(source_ok, FALSE) ~ "missing source data", records == 0 ~ "no eligible fare observations",
                                   sampled_pax < min_pax ~ "insufficient sample", TRUE ~ "supported"),
           median_real = if_else(fare_status == "supported", median_real, NA_real_)) |>
    select(airport, era, period_q, in_denominator, fare_status, sampled_pax, median_real)
}

# =============================================================================
# D7 comparison (C25)
# =============================================================================
d7_compare <- function(cells_lin, cells_geo, pairs, cm) {
  key <- c("airport", "era", "period_q")
  dq <- cm$q$period_q[cm$q$imputed & !is.na(cm$q$cpi_q_linear)]
  lv <- cells_lin |> filter(era == "DB1C", in_denominator %in% TRUE, fare_status == "supported", period_q %in% dq) |> select(all_of(key), med_linear = median_real) |>
    inner_join(cells_geo |> filter(era == "DB1C", fare_status == "supported") |> select(all_of(key), med_geometric = median_real), by = key) |>
    mutate(diff_dollars = med_geometric - med_linear, material = ge(diff_dollars, D7_MAT_DOLLARS),
           tolerance_dependent = tol_dep(diff_dollars, D7_MAT_DOLLARS),
           rounding_flip_whole_dollar = round(med_linear) != round(med_geometric))
  pr <- pairs |> filter(era == "DB1C", type == "consecutive", p1 %in% dq | p2 %in% dq)
  cl <- rule_changes(cells_lin, pr); cg <- rule_changes(cells_geo, pr)
  ch <- cl |> select(airport, era, p1, p2, change_linear = change) |>
    inner_join(cg |> select(airport, era, p1, p2, change_geometric = change), by = c("airport", "era", "p1", "p2")) |>
    mutate(diff_pp = change_geometric - change_linear, material = ge(diff_pp, D7_MAT_CHANGE),
           tolerance_dependent = tol_dep(diff_pp, D7_MAT_CHANGE),
           rounding_flip_whole_pct = round(100 * change_linear) != round(100 * change_geometric),
           rounding_flip_tenth_pct = round(1000 * change_linear) != round(1000 * change_geometric))
  fl <- tibble(period_q = dq, a1_floor_linear = a1_floor(cpi_lookup(cm, "linear"), dq), a1_floor_geometric = a1_floor(cpi_lookup(cm, "geometric"), dq))
  material <- any(lv$material) || any(ch$material)
  list(levels = lv, changes = ch, a1_floor = fl,
       decision = tibble(material, rule_outcome = if (material) "geometric (only after the processing-error check, D7 step 2)" else "linear",
                         levels_compared = nrow(lv), changes_compared = nrow(ch),
                         max_abs_diff_dollars = if (nrow(lv)) max(abs(lv$diff_dollars)) else NA_real_,
                         max_abs_diff_pp = if (nrow(ch)) 100 * max(abs(ch$diff_pp)) else NA_real_,
                         rounding_flips = sum(lv$rounding_flip_whole_dollar) + sum(ch$rounding_flip_whole_pct),
                         tolerance_dependent = sum(lv$tolerance_dependent) + sum(ch$tolerance_dependent)))
}

# =============================================================================
# Approvals (C24) and disclosure (C18)
# =============================================================================
APPROVAL_COLS <- c("approval_id", "stage", "decision", "rule_outcome", "results_fingerprint", "decision_record",
                   "decision_record_md5", "approved_at", "approved_by")
STAGE_RESULTS <- list(d7 = c("s9a_cpi.csv", "s9a_levels.csv", "s9a_changes.csv", "s9a_decision.csv"),
                      d4 = c("s9b_cells.csv", "s9b_changes.csv", "s9b_criteria.csv", "s9b_decision.csv"))
read_approvals <- function(f = APPROVALS_FILE) {
  if (!file_exists(f)) return(as_tibble(setNames(replicate(length(APPROVAL_COLS), character(), simplify = FALSE), APPROVAL_COLS)))
  read_csv(f, col_types = cols(.default = "c"), na = character(), show_col_types = FALSE)
}
stage_fingerprint <- function(out, stage) {
  f <- path(out, STAGE_RESULTS[[stage]])
  if (!all(file_exists(f))) return(NA_character_)
  tf <- tempfile(); on.exit(unlink(tf)); writeLines(paste(path_file(f), prov_md5(f)), tf); prov_md5(tf)
}
# Owner action: approve a stage's decision. Refuses anything but the preregistered rule outcome.
approve_stage <- function(stage, decision, record, out = "outputs/phase0b", approvals_file = APPROVALS_FILE, now = Sys.time()) {
  stopifnot(stage %in% c("d7", "d4"))
  fp <- stage_fingerprint(out, stage)
  if (is.na(fp)) return(list(ok = FALSE, msg = glue("REFUSED: stage {stage} results not found in {out}")))
  dec <- read_csv(path(out, STAGE_RESULTS[[stage]][4]), col_types = cols(.default = "c"), show_col_types = FALSE)
  allowed <- if (stage == "d7") (if (dec$rule_outcome == "linear") "linear" else "geometric") else dec$rule_outcome
  if (!identical(decision, allowed))
    return(list(ok = FALSE, msg = glue("REFUSED: the preregistered rule gives '{allowed}', not '{decision}'")))
  if (!file_exists(record)) return(list(ok = FALSE, msg = glue("REFUSED: decision record {record} not found")))
  # D7 step 2 (C28): a material D7 result can be approved as 'geometric' only if the decision record
  # documents the processing-error investigation and its result. If an error was found, it is fixed
  # and stage A re-run instead (new results, new fingerprint): this approval path is then not reached.
  if (stage == "d7" && identical(dec$material, "TRUE") &&
      !any(grepl("^Processing-error check: no error found", readLines(record, warn = FALSE))))
    return(list(ok = FALSE, msg = glue("REFUSED: D7 is material; the decision record must document the processing-error check ",
                                       "(a line 'Processing-error check: no error found ...') before geometric can be approved (D7 step 2)")))
  ap <- read_approvals(approvals_file)
  row <- tibble(approval_id = as.character(nrow(ap) + 1L), stage, decision, rule_outcome = dec$rule_outcome,
                results_fingerprint = fp, decision_record = as.character(record), decision_record_md5 = prov_md5(record),
                approved_at = prov_stamp(now), approved_by = "owner")
  dir_create(path_dir(approvals_file))
  if (!file_exists(approvals_file)) write_csv(row, approvals_file, na = "") else {
    before <- readLines(approvals_file); write_csv(row, approvals_file, append = TRUE, na = "")
    if (!identical(readLines(approvals_file)[seq_along(before)], before)) stop("Approvals append-only guard failed", call. = FALSE)
  }
  list(ok = TRUE, msg = glue("approved {stage} = {decision} (approval {row$approval_id})"), row = row)
}
# Valid approval = latest approval for the stage whose fingerprint matches the
# CURRENT results and whose decision record is unchanged. Otherwise NULL.
valid_approval <- function(stage, out, approvals_file = APPROVALS_FILE) {
  ap <- read_approvals(approvals_file); ap <- ap[ap$stage == stage, , drop = FALSE]
  if (!nrow(ap)) return(NULL)
  a <- ap[nrow(ap), ]
  fp <- stage_fingerprint(out, stage)
  if (is.na(fp) || a$results_fingerprint != fp) return(NULL)
  if (!file_exists(a$decision_record) || prov_md5(a$decision_record) != a$decision_record_md5) return(NULL)
  a
}

DISCLOSURE <- c(
  s9a_cpi.csv = "eligible after review: CPI values (public BLS data)",
  s9a_levels.csv = "RESTRICTED: DB1C fare levels and differences (V_Yield unresolved)",
  s9a_changes.csv = "RESTRICTED: DB1C fare changes and differences (can reveal levels)",
  s9a_a1_floor.csv = "eligible after review: CPI-derived floor values",
  s9a_decision.csv = "RESTRICTED: maximum fare differences (review before release)",
  s9b_cells.csv = "RESTRICTED: fare levels and differences, both eras",
  s9b_changes.csv = "RESTRICTED: fare changes and differences, both eras",
  s9b_criteria.csv = "RESTRICTED: maximum and median fare differences",
  s9b_decision.csv = "eligible after review: decision and counts",
  s9b_db1c_validity.csv = "eligible after review: DB1C cell statuses and passenger counts",
  s9c_coverage_cells.csv = "eligible after review: statuses and passenger counts",
  s9c_coverage_summary.csv = "eligible after review: coverage counts",
  s9c_annual_fallback.csv = "eligible after review: passenger counts",
  s9c_status_changes.csv = "eligible after review: statuses and passenger counts")
write_disclosure <- function(out, stage_prefix) {
  f <- names(DISCLOSURE)[startsWith(names(DISCLOSURE), stage_prefix) & file_exists(path(out, names(DISCLOSURE)))]
  write_csv(tibble(file = f, classification = unname(DISCLOSURE[f]),
                   rule = "C18: private evidence kept in full; RESTRICTED files never published while V_Yield is unresolved; public release audited incl. Git history"),
            path(out, glue("{stage_prefix}_disclosure_manifest.csv")))
}
# Release filter: only files classified 'eligible after review' may pass; unknown files are refused.
release_filter <- function(files) {
  cls <- unname(DISCLOSURE[path_file(files)])
  tibble(file = files, classification = coalesce(cls, "UNKNOWN (refused)"),
         allowed = !is.na(cls) & startsWith(cls, "eligible after review"))
}

# =============================================================================
# Shared input loading (custody, completeness, integrity: blocking; as S7/S8)
# =============================================================================
s9_inputs <- function(read_fun, t100_dir, reg_file, db1b_prov_file, db1c_prov_file, verify_raw_zips, add, note_fail) {
  reg <- read_register(reg_file)
  qframe <- db1c_quarter_frame(DB1C_FIRST_MONTH, DB1C_EXPECTED_LATEST)
  msrc <- db1c_month_sources(DB1C_FIRST_MONTH, DB1C_EXPECTED_LATEST, read_prov(db1c_prov_file), reg, verify_raw_zips = verify_raw_zips)
  qstat <- db1c_quarter_status(qframe, msrc)
  add(chk("S9-I00", "Custody (C9)", "How raw DB1C zip custody is established in this run", FALSE, NA,
          if (verify_raw_zips) "raw zips re-hashed in this run" else "raw zips NOT re-hashed; inherited from S5 (S5-C01)"))
  bad <- filter(msrc, !source_ok); note_fail("S9-I01", select(bad, period, issue))
  add(chk("S9-I01", "Completeness / D3", "Every DB1C reporting month has a validated, unchanged cache", TRUE, !nrow(bad),
          if (nrow(bad)) paste(glue("{bad$period}: {bad$issue}"), collapse = "; ") else glue("{nrow(msrc)}/{nrow(msrc)} months")))
  db1c <- list(); bad_int <- 0
  for (i in which(msrc$source_ok)) {
    a <- assign_db1c_reporting_quarter(read_fun(msrc$cache_file[i]), msrc$ym[i])
    bad_int <- bad_int + a$rpquarter_mismatch + a$month_mismatch + a$mktid_mismatch + (!a$mktid_is_character)
    db1c[[length(db1c) + 1]] <- a$data |> transmute(era = "DB1C", period_q, Origin, Dest, OriginState, DestState,
      Passengers = as.numeric(Passengers), fare = as.numeric(MktAmount), v_yield = V_Yield, valid_flag = V_Yield %in% "0")
  }
  db1c <- bind_rows(db1c)
  if (bad_int > 0) note_fail("S9-I02", tibble(period = "DB1C caches", issue = glue("{bad_int} disagreements")))
  add(chk("S9-I02", "Integrity / D3", "DB1C reporting-quarter assignment integrity", TRUE, bad_int == 0, glue("{bad_int} disagreements")))
  db1b_q <- seq(q_parse(DB1B_FIRST_QUARTER), q_parse(DB1B_LAST_QUARTER))
  bprov <- read_prov(db1b_prov_file)
  bsrc <- bind_rows(lapply(q_label(db1b_q), function(per) {
    p <- if (nrow(bprov)) bprov[bprov$source == "DB1B" & bprov$period == per, , drop = FALSE] else bprov
    issue <- if (nrow(p) != 1) "no provenance row" else if (p$processing_version != DB1B_PROCESSING_VERSION) "processing version"
      else if (!file_exists(p$local_file)) "cache missing" else if (prov_md5(p$local_file) != p$cache_md5) "cache checksum changed" else NA_character_
    tibble(era = "DB1B", period_q = per, source_ok = is.na(issue), source_issue = coalesce(issue, ""), file = if (nrow(p) == 1) p$local_file else NA_character_)
  }))
  bad <- filter(bsrc, !source_ok); note_fail("S9-I03", select(bad, period = period_q, issue = source_issue))
  add(chk("S9-I03", "Completeness / custody", "Every DB1B quarter has a validated, unchanged cache", TRUE, !nrow(bad),
          if (nrow(bad)) paste(glue("{bad$period_q}: {bad$source_issue}"), collapse = "; ") else glue("{nrow(bsrc)}/{nrow(bsrc)} quarters")))
  db1b <- bind_rows(lapply(bsrc$file[bsrc$source_ok], function(f) read_fun(f) |>
    transmute(era = "DB1B", period_q = sprintf("%dQ%d", as.integer(Year), as.integer(Quarter)), Origin, Dest, OriginState, DestState,
              Passengers = as.numeric(Passengers), fare = as.numeric(MktFare), v_yield = NA_character_, valid_flag = as.numeric(BulkFare) %in% 0)))
  t100_files <- dir_ls(t100_dir, regexp = "/T100_[0-9]{4}\\.csv$", recurse = FALSE)
  cust <- vapply(t100_files, function(f) verify_registered(f, reg_file)$ok, logical(1))
  note_fail("S9-I04", tibble(period = path_file(t100_files[!cust]), issue = "unregistered or changed"))
  add(chk("S9-I04", "Custody", "Every T-100 file is registered and unchanged", TRUE, length(t100_files) > 0 && all(cust),
          if (all(cust)) glue("{length(t100_files)} files") else paste(path_file(t100_files[!cust]), collapse = ", ")))
  scans <- lapply(t100_files[cust], scan_t100_file)
  mstat <- t100_month_status(bind_rows(lapply(scans, `[[`, "month_rows")), ym_parse(T100_FIRST_MONTH), ym_parse(T100_EXPECTED_LATEST))
  inb <- t100_inbound(bind_rows(lapply(scans, `[[`, "inscope"))); rm(scans)
  badt <- filter(mstat, status != "complete"); note_fail("S9-I05", tibble(period = ym_lab(badt$ym), issue = badt$status))
  add(chk("S9-I05", "Completeness", "Every T-100 month complete", TRUE, !nrow(badt), if (nrow(badt)) glue("{nrow(badt)} months") else glue("{nrow(mstat)}/{nrow(mstat)} months")))
  disc <- discover_airports(inb)
  add(chk("S9-I06", "§2 discovery", "Airports from the full T-100 history", TRUE, length(disc$qualifying) > 0, paste(disc$qualifying, collapse = ", ")))
  eq <- era_quarters(DB1B_FIRST_QUARTER, DB1B_LAST_QUARTER, qstat)
  grid <- t100_service_grid(inb, disc$qualifying, mstat, sort(unique(eq$q)))
  src <- bind_rows(select(bsrc, era, period_q, source_ok, source_issue),
                   qstat |> transmute(era = "DB1C", period_q, source_ok = status == "complete", source_issue = ""))
  creg <- reg[reg$source == "CPI", , drop = FALSE]; superseded <- reg$supersedes[reg$supersedes != ""]
  creg <- creg[!creg$register_id %in% superseded, , drop = FALSE]
  cpi_ok <- nrow(creg) >= 1 && verify_registered(creg$local_file[nrow(creg)], reg_file)$ok
  note_fail("S9-I07", if (cpi_ok) tibble() else tibble(period = "CPI", issue = "no registered, unchanged CPI file"))
  add(chk("S9-I07", "Custody", "Registered CPI file present and unchanged", TRUE, cpi_ok, if (cpi_ok) path_file(creg$local_file[nrow(creg)]) else "missing"))
  cm <- if (cpi_ok) cpi_methods(read_bls_cpi(creg$local_file[nrow(creg)])) else NULL
  fare_q <- eq$period_q[eq$era == "DB1B" | eq$db1c_quarter_class %in% c("complete", "missing source data")]
  miss_q <- if (is.null(cm)) fare_q else setdiff(fare_q, cm$q$period_q[!is.na(cm$q$cpi_q_linear)])
  note_fail("S9-I08", tibble(period = miss_q, issue = rep("CPI quarter incomplete", length(miss_q))))
  add(chk("S9-I08", "G6 / C26", "CPI complete (three months) for every fare quarter", TRUE, !length(miss_q),
          if (length(miss_q)) paste(miss_q, collapse = ", ") else glue("{length(fare_q)}/{length(fare_q)} quarters; imputed months: {paste(cm$imputed_months, collapse = ', ')}")))
  # Only fare-quarter records are screened: the incomplete DB1C quarter is not a fare cell (D3) and needs no CPI.
  od <- bind_rows(db1b, db1c) |> filter(period_q %in% fare_q)
  list(od = od, disc = disc, grid = grid, eq = eq, src = src, cm = cm)
}

# =============================================================================
# Stage runners
# =============================================================================
s9_start <- function(out, prefixes) {
  dir_create(out)
  for (p in prefixes) {                                    # invalidate this stage and all downstream working outputs (C24)
    st <- dir_ls(out, regexp = glue("/{p}_[^/]*$"), recurse = FALSE)
    if (length(st)) { file_delete(st[!dir_exists(st)]); if (any(dir_exists(st))) dir_delete(st[dir_exists(st)]) }
  }
  e <- new.env(); e$checks <- list(); e$failed <- list(); e$t0 <- Sys.time()
  e$add <- function(x) e$checks[[length(e$checks) + 1]] <- x
  e$note_fail <- function(id, d) if (nrow(d)) e$failed[[length(e$failed) + 1]] <- mutate(d, across(everything(), as.character), failed_check = id, .before = 1)
  e
}
s9_blocked <- function(e) any(vapply(e$checks, function(x) isTRUE(x$blocking) && x$status == "FAIL", logical(1)))
s9_finish <- function(e, out, prefix, title, verify_raw_zips, extra = character()) {
  res <- bind_rows(e$checks); write_csv(res, path(out, glue("{prefix}_checks.csv")))
  bf <- filter(res, blocking, status == "FAIL")
  if (nrow(bf)) {
    fd <- path(out, glue("{prefix}_failed_run")); dir_create(fd)
    write_csv(if (length(e$failed)) bind_rows(e$failed) else tibble(failed_check = bf$id, period = "", issue = bf$detail), path(fd, "failure_evidence.csv"))
  } else write_disclosure(out, prefix)
  verdict <- if (nrow(bf)) "FAIL — blocking checks not passed (fail-closed: no result tables)" else "PASS — all blocking checks passed"
  md <- c(glue("# PGH · Phase 0B S9 {title}"), "",
          glue("Generated {format(Sys.time(), '%Y-%m-%d %H:%M %Z')} by R/07_phase0b_s9.R ({S9_VERSION}; {round(as.numeric(difftime(Sys.time(), e$t0, units = 'mins')), 1)} min; raw zips re-hashed: {verify_raw_zips})."),
          "Criteria: `decisions/2026-12-11_phase0b_preregistration.md` rule 7, D7, D4, C6; `decisions/2026-12-11_s9_implementation_decisions.md` C18–C28.", "",
          "**PROVISIONAL DIAGNOSTIC.** DB1C figures use the provisional `V_Yield == \"0\"` screen (`V_Yield` UNRESOLVED). No fare conclusion, no cross-era series. ",
          "Files classified RESTRICTED in the disclosure manifest are private evidence and are never published while `V_Yield` is unresolved (C18).", "",
          extra, "", glue("## Verdict: {verdict}"), "",
          "| ID | Decision | Check | Blocking | Status | Detail |", "|---|---|---|---|---|---|",
          glue("| {res$id} | {res$decision} | {res$check} | {ifelse(res$blocking, 'yes', 'no')} | {res$status} | {gsub('\\\\|', '/', res$detail)} |"))
  writeLines(md, path(out, glue("{prefix}_report.md")))
  list(checks = res, blocking_fail = nrow(bf) > 0, verdict = verdict)
}
std_args <- function(read_fun, t100_dir, reg_file, db1b_prov_file, db1c_prov_file, verify_raw_zips)
  list(read_fun = read_fun, t100_dir = t100_dir, reg_file = reg_file, db1b_prov_file = db1b_prov_file,
       db1c_prov_file = db1c_prov_file, verify_raw_zips = verify_raw_zips)

# ---- Stage A: D7 ----------------------------------------------------------------
run_s9a <- function(out = "outputs/phase0b", read_fun = read_cache, t100_dir = "data/raw/t100", reg_file = REGISTER_FILE,
                    db1b_prov_file = DB1B_PROV_FILE, db1c_prov_file = DB1C_PROV_FILE, verify_raw_zips = FALSE) {
  e <- s9_start(out, c("s9a", "s9b", "s9c"))
  inp <- s9_inputs(read_fun, t100_dir, reg_file, db1b_prov_file, db1c_prov_file, verify_raw_zips, e$add, e$note_fail)
  if (s9_blocked(e)) return(s9_finish(e, out, "s9a", "stage A (D7)", verify_raw_zips))
  cl <- cpi_lookup(inp$cm, "linear"); cg <- cpi_lookup(inp$cm, "geometric")
  od <- filter(inp$od, era == "DB1C")
  sl <- screen_rule(od, inp$disc$qualifying, "nominal25", cl); sg <- screen_rule(od, inp$disc$qualifying, "nominal25", cg)
  cells_l <- bind_rows(rule_cells(sl, inp$grid, inp$eq, inp$src, RULES[["nominal25"]]), island_cells(sl, inp$eq, inp$src))
  cells_g <- bind_rows(rule_cells(sg, inp$grid, inp$eq, inp$src, RULES[["nominal25"]]), island_cells(sg, inp$eq, inp$src))
  r <- d7_compare(cells_l, cells_g, change_pairs(inp$eq), inp$cm)
  e$add(chk("S9-A01", "D7", "Imputed CPI months (only these differ between methods)", FALSE, NA, paste(inp$cm$imputed_months, collapse = ", ")))
  e$add(chk("S9-A02", "D7", "Base (2024 average) identical under both methods", TRUE, abs(inp$cm$base[["linear"]] - inp$cm$base[["geometric"]]) < 1e-12,
            sprintf("linear %.6f; geometric %.6f", inp$cm$base[["linear"]], inp$cm$base[["geometric"]])))
  e$add(chk("S9-A03", "D7 (C25)", "Practical materiality ($1 real fare; 1 pp change; unrounded)", FALSE, NA,
            glue("{if (r$decision$material) 'MATERIAL' else 'not material'}: {r$decision$levels_compared} cell levels, {r$decision$changes_compared} changes compared; ",
                 "rounding flips {r$decision$rounding_flips} (reported, never material); tolerance-dependent classifications {r$decision$tolerance_dependent}. ",
                 "Rule outcome: {r$decision$rule_outcome}")))
  write_csv(inp$cm$q |> select(-q), path(out, "s9a_cpi.csv"))
  write_csv(r$levels, path(out, "s9a_levels.csv")); write_csv(r$changes, path(out, "s9a_changes.csv"))
  write_csv(r$a1_floor, path(out, "s9a_a1_floor.csv")); write_csv(r$decision, path(out, "s9a_decision.csv"))
  s9_finish(e, out, "s9a", "stage A (D7 CPI imputation sensitivity)", verify_raw_zips,
            c(glue("**Rule outcome:** {r$decision$rule_outcome}. Stage B runs only after the owner approves this outcome "),
              "(`Rscript R/07_phase0b_s9.R approve d7 <decision> <decision record>`; C24)."))
}

# ---- Stage B: D4 ----------------------------------------------------------------
run_s9b <- function(out = "outputs/phase0b", read_fun = read_cache, t100_dir = "data/raw/t100", reg_file = REGISTER_FILE,
                    db1b_prov_file = DB1B_PROV_FILE, db1c_prov_file = DB1C_PROV_FILE, verify_raw_zips = FALSE,
                    approvals_file = APPROVALS_FILE, interval_fun = change_interval) {
  e <- s9_start(out, c("s9b", "s9c"))
  a7 <- valid_approval("d7", out, approvals_file)
  e$add(chk("S9-G01", "C24 gate", "Valid owner approval of stage A (fingerprint and decision record unchanged)", TRUE, !is.null(a7),
            if (is.null(a7)) "no valid D7 approval for the current stage-A results" else glue("approval {a7$approval_id}: CPI {a7$decision}")))
  if (is.null(a7)) { e$note_fail("S9-G01", tibble(period = "stage A", issue = "no valid approval")); return(s9_finish(e, out, "s9b", "stage B (D4)", verify_raw_zips)) }
  inp <- s9_inputs(read_fun, t100_dir, reg_file, db1b_prov_file, db1c_prov_file, verify_raw_zips, e$add, e$note_fail)
  if (s9_blocked(e)) return(s9_finish(e, out, "s9b", "stage B (D4)", verify_raw_zips))
  cpi <- cpi_lookup(inp$cm, a7$decision); pairs <- change_pairs(inp$eq)
  scr <- lapply(names(RULES), function(r) screen_rule(inp$od, inp$disc$qualifying, r, cpi)); names(scr) <- names(RULES)
  cells <- lapply(names(RULES), function(r) rule_cells(scr[[r]], inp$grid, inp$eq, inp$src, RULES[[r]])); names(cells) <- names(RULES)
  cmp <- lapply(c("a1", "a2"), function(a) compare_rule(cells$nominal25, cells[[a]], scr$nominal25$kept, pairs, a, interval_fun)); names(cmp) <- c("a1", "a2")
  crit <- bind_rows(cmp$a1$criteria, cmp$a2$criteria)
  dec <- d4_decision(crit) |> mutate(cpi_method = a7$decision, d7_approval_id = a7$approval_id)
  od1c <- filter(inp$od, era == "DB1C")
  vdb <- bind_rows(lapply(c("documented_v1", "provisional_v0", "floor_only"), function(rule) {
    o <- od1c |> mutate(valid_flag = switch(rule, documented_v1 = v_yield %in% "1", provisional_v0 = v_yield %in% "0", floor_only = TRUE))
    rule_cells(screen_rule(o, inp$disc$qualifying, "nominal25", cpi), inp$grid, inp$eq, inp$src, RULES[["nominal25"]]) |>
      filter(era == "DB1C", in_denominator %in% TRUE) |> group_by(fare_status) |>
      summarise(cells = n(), sampled_pax = sum(sampled_pax), .groups = "drop") |> mutate(validity_rule = rule, .before = 1)
  })) |> mutate(note = "Descriptive validation only; V_Yield UNRESOLVED; no decision")
  for (a in c("a1", "a2")) e$add(chk(glue("S9-B0{match(a, c('a1', 'a2'))}"), glue("D4 {toupper(a)}{if (a == 'a2') ' (descriptive)' else ''}"),
    glue("Practical materiality vs $25 nominal: (a) status changes, (b) reversals, (c) >= 1% / >= 1 pp"), FALSE, NA,
    with(cmp[[a]]$criteria, glue("{if (material) 'MATERIAL' else 'not material'}: (a) {a_status_changes}; (b) {b_reversals} reversals ({neutralizations} neutralizations reported); ",
                                 "(c) {c_level} levels, {c_change} changes; tolerance-dependent {tolerance_dependent}; max |diff| {sprintf('%.2f%%', max_abs_diff_pct)}, {sprintf('%.2f', max_abs_diff_pp)} pp"))))
  e$add(chk("S9-B03", "D4 decision", "Primary floor by the preregistered rule (A1 alone decides)", FALSE, NA, glue("{dec$rule_outcome}: {dec$basis}")))
  write_csv(bind_rows(cmp$a1$cells, cmp$a2$cells), path(out, "s9b_cells.csv"))
  write_csv(bind_rows(cmp$a1$changes, cmp$a2$changes), path(out, "s9b_changes.csv"))
  write_csv(crit, path(out, "s9b_criteria.csv")); write_csv(dec, path(out, "s9b_decision.csv"))
  write_csv(vdb, path(out, "s9b_db1c_validity.csv"))
  s9_finish(e, out, "s9b", "stage B (D4 fare-floor sensitivity)", verify_raw_zips,
            c(glue("**CPI method (approved, D7):** {a7$decision} (approval {a7$approval_id}). **Rule outcome:** {dec$rule_outcome}. "),
              "If A1, a dated amendment record is required before approval (D4). Stage C runs only after the owner approves (`approve d4 ...`; C24)."))
}

# ---- Stage C: C6 recompute ------------------------------------------------------
run_s9c <- function(out = "outputs/phase0b", read_fun = read_cache, t100_dir = "data/raw/t100", reg_file = REGISTER_FILE,
                    db1b_prov_file = DB1B_PROV_FILE, db1c_prov_file = DB1C_PROV_FILE, verify_raw_zips = FALSE,
                    approvals_file = APPROVALS_FILE) {
  e <- s9_start(out, "s9c")
  a7 <- valid_approval("d7", out, approvals_file); a4 <- valid_approval("d4", out, approvals_file)
  chain_ok <- !is.null(a7) && !is.null(a4) &&
    identical(read_csv(path(out, "s9b_decision.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)$d7_approval_id, a7$approval_id)
  e$add(chk("S9-G02", "C24 gate", "Valid owner approvals of stages A and B, B built on the current A approval", TRUE, chain_ok,
            if (chain_ok) glue("CPI {a7$decision} (approval {a7$approval_id}); floor {a4$decision} (approval {a4$approval_id})") else "missing, stale or broken approval chain"))
  if (!chain_ok) { e$note_fail("S9-G02", tibble(period = "stages A/B", issue = "no valid approval chain")); return(s9_finish(e, out, "s9c", "stage C (C6)", verify_raw_zips)) }
  inp <- s9_inputs(read_fun, t100_dir, reg_file, db1b_prov_file, db1c_prov_file, verify_raw_zips, e$add, e$note_fail)
  if (s9_blocked(e)) return(s9_finish(e, out, "s9c", "stage C (C6)", verify_raw_zips))
  cpi <- cpi_lookup(inp$cm, a7$decision)
  base <- rule_cells(screen_rule(inp$od, inp$disc$qualifying, "nominal25", cpi), inp$grid, inp$eq, inp$src, RULES[["nominal25"]])
  prim <- rule_cells(screen_rule(inp$od, inp$disc$qualifying, a4$decision, cpi), inp$grid, inp$eq, inp$src, RULES[[a4$decision]])
  cov <- coverage_summary(prim); fb <- annual_fallback(prim, inp$eq)
  sc <- base |> select(airport, era, period_q, in_denominator, status_s7 = fare_status, pax_s7 = sampled_pax) |>
    inner_join(prim |> select(airport, era, period_q, status_primary = fare_status, pax_primary = sampled_pax), by = c("airport", "era", "period_q")) |>
    filter(status_s7 != status_primary)
  r <- cov[cov$scope == "all eras", ]
  e$add(chk("S9-C01", "C6 coverage", glue("Coverage under the approved floor ({a4$decision}); >= 95% of expected airport-quarters"), FALSE, r$meets_95,
            glue("{r$supported}/{r$expected_cells} supported ({sprintf('%.1f%%', 100 * r$coverage)}); status changes vs S7: {nrow(sc)}")))
  e$add(chk("S9-C02", "C6 / C8 annual fallback", "Annual fallback under the approved floor (C8 rules unchanged)", FALSE, NA,
            { n <- filter(fb, fallback_needed); if (nrow(n)) paste(glue("{n$airport} {n$era} {n$year}: {n$annual_status}"), collapse = "; ") else "no airport-year needs the fallback" }))
  write_csv(prim |> select(-median_real), path(out, "s9c_coverage_cells.csv"))
  write_csv(cov, path(out, "s9c_coverage_summary.csv")); write_csv(fb, path(out, "s9c_annual_fallback.csv"))
  write_csv(sc, path(out, "s9c_status_changes.csv"))
  s9_finish(e, out, "s9c", "stage C (C6 coverage recomputed under the approved floor)", verify_raw_zips,
            glue("**Approved:** CPI {a7$decision}; primary floor {a4$decision}. These values replace the provisional S7 coverage for S11 (C6)."))
}
