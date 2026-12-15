# =============================================================================
# PGH · Phase 2 — preregistered assessments of H0-H4 (implementation P2-2)
# -----------------------------------------------------------------------------
# Frozen preregistration: decisions/2026-12-12_phase2_plan_and_preregistration.md
# (revision 4 as corrected; frozen at commit 8f5c3b3). Section numbers (§) and
# rule names (W-a..W-f, Q6-1..Q6-7, S-1..S-5, T1a..T3e, L1..L7, rules F, C, H4,
# H0) refer to that record. Nothing here adds a threshold, window or rule.
#
# Reads only the 11 eligible Phase 1 datasets in data/processed (§3); refuses
# any *_restricted file (R2, R7). Never writes to data/ or decisions/.
# Stage A (structural, §11 P2-4a) and stage B (statistics and outcomes,
# P2-4b) are separate functions; stage A outputs are checked to contain no
# statistic (p2_assert_structural).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tibble); library(fs); library(tidyr); library(glue) })

P2_IMPLEMENTATION <- "P2-2"
P2_PREREG         <- "decisions/2026-12-12_phase2_plan_and_preregistration.md"
P2_PREREG_COMMIT  <- "8f5c3b3"
P2_MANIFEST       <- "decisions/evidence/2026-12-12_p1_gate/build_B/p1_manifest.csv"
P2_ISLAND         <- "ISLAND-WIDE"
P2_FARE_END       <- "2025Q2"                                   # K2: no fare after 2025Q2
P2_EXPLORATORY    <- "exploratory - not a preregistered assessment"

# §3: the 11 eligible Phase 1 files (outbound readiness is integrity-checked, never used)
P2_INPUTS <- c("p1_fare_cells", "p1_fare_annual", "p1_fare_seasonality", "p1_market_fares", "p1_market_fares_annual",
               "p1_fixed_basket_links", "p1_fixed_basket_chains", "p1_access_monthly", "p1_access_routes_monthly",
               "p1_capacity_seasonality", "p1_outbound_readiness")

# §9: owner-defined practical materiality thresholds (small < [1]; moderate < [2]; large >= [2])
P2_BANDS <- list(level = c(0.05, 0.10), amplitude = c(0.10, 0.20))

# ----------------------------------------------------------------------------- periods (§2, §5)
q_num   <- function(p) as.integer(substr(p, 1, 4)) * 4L + as.integer(substr(p, 6, 6)) - 1L
q_lab   <- function(n) paste0(n %/% 4L, "Q", n %% 4L + 1L)
q_seq   <- function(a, b) q_lab(q_num(a):q_num(b))
ym_seq  <- function(a, b) { s <- seq(as.Date(paste0(a, "-01")), as.Date(paste0(b, "-01")), by = "month"); format(s, "%Y-%m") }

P2_FARE_WINDOWS <- list(                                       # W-a, W-b, W-d
  primary   = list(start = c("2010Q1", "2012Q4"), end = c("2022Q3", "2025Q2"), min_n = 9L),
  two_year  = list(start = c("2010Q1", "2011Q4"), end = c("2023Q3", "2025Q2"), min_n = 6L),
  four_year = list(start = c("2010Q1", "2013Q4"), end = c("2021Q3", "2025Q2"), min_n = 12L))
P2_ACCESS_WINDOWS <- list(                                     # W-c, W-d (complete calendar years)
  primary = list(start = 2010:2012, end = 2023:2025), two_year = list(start = 2010:2011, end = 2024:2025),
  four_year = list(start = 2010:2013, end = 2022:2025))
P2_CAP_SEAS_WINDOWS <- list(                                   # W-e (capacity)
  primary = list(start = 2010:2012, end = 2023:2025, min_y = 2L), two_year = list(start = 2010:2011, end = 2024:2025, min_y = 2L),
  four_year = list(start = 2010:2013, end = 2022:2025, min_y = 3L))
P2_FARE_SEAS_WINDOWS <- list(                                  # W-e (fares; DB1B complete era-years)
  primary = list(start = 2010:2012, end = 2022:2024, min_y = 2L), two_year = list(start = 2010:2011, end = 2023:2024, min_y = 2L),
  four_year = list(start = 2010:2013, end = 2021:2024, min_y = 3L))
P2_FARE_ALIGNED_ACCESS <- list(                                # §2 juxtaposition only; W-c blocks
  start = list(ym_seq("2010-01", "2010-12"), ym_seq("2011-01", "2011-12"), ym_seq("2012-01", "2012-12")),
  end   = list(ym_seq("2022-07", "2023-06"), ym_seq("2023-07", "2024-06"), ym_seq("2024-07", "2025-06")))

# ----------------------------------------------------------------------------- Q6 (§6)
P2_Q6_PRIMARY <- list(w1 = 10, w2 = 0.50, w3 = 10, w4 = 0.50)
P2_Q6_ALTERNATIVES <- list(w1 = c(5, 20), w2 = c(0.33, 0.67), w3 = c(5, 20), w4 = c(0.33, 0.67))
p2_q6_configs <- function() {
  cf <- list(primary = P2_Q6_PRIMARY)
  for (w in names(P2_Q6_ALTERNATIVES)) for (v in P2_Q6_ALTERNATIVES[[w]]) { x <- P2_Q6_PRIMARY; x[[w]] <- v; cf[[paste0(w, "=", v)]] <- x }
  cf
}

# ----------------------------------------------------------------------------- guards (§2, §3, §4)
p2_guard_path <- function(f) { if (grepl("_restricted", basename(f))) stop("R2/R7: restricted file refused: ", basename(f)); invisible(f) }
p2_guard_fare <- function(df, what) {
  if (!nrow(df)) return(invisible(df))
  if (!"era" %in% names(df)) stop("K2/R1: fare table without era: ", what)
  if (any(df$era != "DB1B" | is.na(df$era))) stop("K2/K3: non-DB1B fare rows refused in ", what)
  pq <- intersect(c("period_q", "p2"), names(df))
  for (c in pq) if (any(q_num(df[[c]]) > q_num(P2_FARE_END), na.rm = TRUE)) stop("K2: fare period after ", P2_FARE_END, " in ", what)
  if (!length(pq) && "year" %in% names(df) && any(df$year > 2025, na.rm = TRUE)) stop("K2: fare year after 2025 in ", what)
  invisible(df)
}
P2_R8_PATTERN <- "(^|_)(mean|max|min|avg|average)(_|$)"
p2_assert_r8 <- function(df, what) {                           # fare outputs: no mean/max/min column (§4)
  bad <- grep(P2_R8_PATTERN, names(df), value = TRUE, ignore.case = TRUE)
  if (length(bad)) stop("R8: mean/max/min column in fare output ", what, ": ", paste(bad, collapse = ", "))
  invisible(df)
}
P2_STATISTIC_COLUMNS <- c("c1_observed_all", "c2_observed_common", "c3_reweighted_common", "index_c1", "index_c2", "index_c3",
                          "median_real", "median_real_year", "seasonal_ratio", "p25_real", "p75_real", "iqr_ratio", "seats", "passengers",
                          "departures_performed", "departures_scheduled", "nonstop_origins", "load_factor", "performed_to_scheduled",
                          "value", "start_value", "end_value", "change", "band", "direction", "amplitude", "mrsd", "slope", "outcome", "provisional_outcome", "status_lens")
p2_assert_structural <- function(df, what) {                   # §11 P2-4a: no statistic in stage A outputs
  bad <- intersect(names(df), P2_STATISTIC_COLUMNS)
  if (length(bad)) stop("Stage A boundary: statistic column in ", what, ": ", paste(bad, collapse = ", "))
  invisible(df)
}

# ----------------------------------------------------------------------------- inputs and integrity (§3)
p2_read <- function(root, name) {
  if (!name %in% P2_INPUTS) stop("Not an eligible Phase 2 input: ", name)
  f <- path(root, "data/processed", paste0(name, ".csv")); p2_guard_path(f)
  hdr <- names(read_csv(f, n_max = 0, show_col_types = FALSE, col_types = cols(.default = "c")))
  chr <- intersect(c("period_q", "p1", "p2", "month", "unit", "era", "origin", "dest", "origin_id", "dest_id"), hdr)
  spec <- do.call(cols, c(setNames(rep(list(col_character()), length(chr)), chr), list(.default = col_guess())))
  d <- read_csv(f, show_col_types = FALSE, guess_max = 1e6, na = c("", "NA"), progress = FALSE, col_types = spec)
  for (c in intersect(c("computed", "eligible", "in_denominator"), names(d))) d[[c]] <- as.logical(d[[c]])
  d
}
p2_load <- function(root) setNames(lapply(P2_INPUTS, function(n) p2_read(root, n)), P2_INPUTS)

p2_git <- function(root, args) {
  out <- suppressWarnings(system2("git", c("-C", shQuote(root), args), stdout = TRUE, stderr = TRUE))
  list(status = if (is.null(attr(out, "status"))) 0L else attr(out, "status"), out = out)
}
p2_frozen_check <- function(root) {
  st <- system2("Rscript", "R/12_phase1_compare.R frozen", stdout = FALSE, stderr = FALSE)
  list(ok = st == 0, detail = if (st == 0) "R/12_phase1_compare.R frozen: PASS" else "R/12_phase1_compare.R frozen: FAIL")
}
P2_PROTECTED <- c("R/functions/p1_measures.R", "R/11_phase1_build.R", "R/12_phase1_compare.R", "contract")
p2_integrity <- function(root, manifest = path(root, P2_MANIFEST), git = p2_git, frozen = p2_frozen_check) {
  rows <- list(); add <- function(id, item, ok, detail) rows[[length(rows) + 1]] <<- tibble(id, item, result = if (isTRUE(ok)) "PASS" else "FAIL", detail = as.character(detail))
  a <- git(root, c("merge-base", "--is-ancestor", "phase1-closed", "HEAD"))
  add("I1", "HEAD descends from phase1-closed", a$status == 0, if (a$status == 0) "ancestor" else "not an ancestor")
  d <- git(root, c("diff", "--name-only", "phase1-closed", "HEAD", "--", P2_PROTECTED)); w <- git(root, c("status", "--porcelain", "--", P2_PROTECTED))
  add("I2", "No tracked change to Phase 1 code or contract since phase1-closed", d$status == 0 && !length(d$out) && w$status == 0 && !length(w$out),
      paste(c(d$out, w$out), collapse = "; "))
  m <- git(root, c("diff", "--name-status", "--diff-filter=MDR", "phase1-closed", "HEAD", "--", "decisions"))
  wm <- git(root, c("status", "--porcelain", "--", "decisions")); wm_mod <- grep("^( M|M |MM| D|D |R )", wm$out, value = TRUE)
  add("I3", "No approved decision record modified or deleted (additions allowed)", m$status == 0 && !length(m$out) && !length(wm_mod), paste(c(m$out, wm_mod), collapse = "; "))
  man <- if (file_exists(manifest)) read_csv(manifest, col_types = cols(.default = "c"), show_col_types = FALSE) else tibble(file = character(), rows = character(), md5 = character())
  man$name <- path_ext_remove(path_file(man$file))
  bad <- character()
  for (n in P2_INPUTS) {
    f <- path(root, "data/processed", paste0(n, ".csv")); mm <- man[man$name == n, ]
    if (nrow(mm) != 1 || !file_exists(f)) { bad <- c(bad, paste(n, "missing")); next }
    rws <- length(readLines(f, warn = FALSE)) - 1L
    if (!identical(unname(tools::md5sum(f)), mm$md5) || rws != as.integer(mm$rows)) bad <- c(bad, n)
  }
  add("I4", "11 eligible inputs match the Build B manifest (md5, rows)", !length(bad), if (length(bad)) paste(bad, collapse = ", ") else "11/11")
  add("I5", "No restricted input listed", !any(grepl("_restricted", P2_INPUTS)), "R2/R7 guard")
  fz <- frozen(root); add("I6", "Frozen Phase 0B baseline (215 files)", fz$ok, fz$detail)
  bind_rows(rows)
}

# ----------------------------------------------------------------------------- change, band, direction (§5 W-f, §9)
p2_rel_change <- function(start, end) {                         # W-f governs every relative change
  n <- max(length(start), length(end)); start <- rep_len(start, n); end <- rep_len(end, n)
  st <- ifelse(is.na(start) | is.na(end), "missing (insufficient)",
        ifelse(start == 0 & end == 0, "zero to zero (unchanged by convention)",
        ifelse(start == 0, "zero start (undefined; insufficient)", "computed")))
  ch <- ifelse(st == "computed", end / start - 1, ifelse(st == "zero to zero (unchanged by convention)", 0, NA_real_))
  tibble(change = ch, wf_status = st, wf_insufficient = st %in% c("missing (insufficient)", "zero start (undefined; insufficient)"))
}
p2_band <- function(change, kind) {
  th <- P2_BANDS[[kind]]; a <- abs(change)
  ifelse(is.na(a), NA_character_, ifelse(a < th[1], "small", ifelse(a < th[2], "moderate", "large")))
}
p2_small <- function(kind) P2_BANDS[[kind]][1]

# ----------------------------------------------------------------------------- fare windows (W-a, W-b)
p2_fare_window_cover <- function(fc, unit, win, side) {
  qs <- q_seq(win[[side]][1], win[[side]][2])
  d <- fc[fc$unit == unit & fc$era == "DB1B" & fc$period_q %in% qs & fc$computed %in% TRUE, , drop = FALSE]
  per_q <- tabulate(as.integer(substr(d$period_q, 6, 6)), 4)
  tibble(unit = unit, side = side, quarters_in_window = length(qs), supported = nrow(d), min_required = win$min_n,
         per_calendar_quarter = paste(per_q, collapse = "/"), sufficient = nrow(d) >= win$min_n && all(per_q >= 2), balanced = length(unique(per_q)) == 1)
}
p2_fare_window_value <- function(fc, unit, win, side) {
  cv <- p2_fare_window_cover(fc, unit, win, side)
  if (!cv$sufficient) return(NA_real_)
  qs <- q_seq(win[[side]][1], win[[side]][2])
  d <- fc[fc$unit == unit & fc$era == "DB1B" & fc$period_q %in% qs & fc$computed %in% TRUE, , drop = FALSE]
  median(d$median_real)
}

# ----------------------------------------------------------------------------- access windows (W-c)
p2_access_year <- function(am, unit, years, measure) {          # annual totals (or median monthly origins) for complete years
  d <- am[am$unit == unit, , drop = FALSE]; d$year <- as.integer(substr(d$month, 1, 4))
  vapply(years, function(y) {
    x <- d[d$year == y, , drop = FALSE]
    if (nrow(x) != 12 || any(x$month_status == "incomplete month") || anyNA(x[[measure]])) return(NA_real_)
    if (measure == "nonstop_origins") median(x[[measure]]) else sum(x[[measure]])
  }, numeric(1))
}
p2_access_window_value <- function(am, unit, years, measure) {
  if (measure == "nonstop_origins") {
    d <- am[am$unit == unit & as.integer(substr(am$month, 1, 4)) %in% years, , drop = FALSE]
    if (nrow(d) != 12L * length(years) || anyNA(d[[measure]])) return(NA_real_)
    return(median(d[[measure]]))
  }
  a <- p2_access_year(am, unit, years, measure); if (anyNA(a)) NA_real_ else median(a)
}
p2_access_aligned_value <- function(am, unit, blocks, measure) {  # §2 fare-aligned windows: median of block totals
  d <- am[am$unit == unit, , drop = FALSE]
  if (measure == "nonstop_origins") { x <- d[d$month %in% unlist(blocks), , drop = FALSE]
    return(if (nrow(x) != length(unlist(blocks)) || anyNA(x[[measure]])) NA_real_ else median(x[[measure]])) }
  tot <- vapply(blocks, function(b) { x <- d[d$month %in% b, , drop = FALSE]; if (nrow(x) != length(b) || anyNA(x[[measure]])) NA_real_ else sum(x[[measure]]) }, numeric(1))
  if (anyNA(tot)) NA_real_ else median(tot)
}
p2_no_service_months <- function(am, unit, years)                # T2d (secondary, descriptive)
  sum(am$unit == unit & as.integer(substr(am$month, 1, 4)) %in% years & am$month_status == "no scheduled service")

# ----------------------------------------------------------------------------- seasonality (§7 H3)
p2_cap_amplitude <- function(cs) {                               # T3a, T3c (capacity), T3d (capacity)
  cs |> group_by(unit, year) |> summarise(defined = n() == 12L && !anyNA(seasonal_ratio),
    amplitude = if (n() == 12L && !anyNA(seasonal_ratio)) max(seasonal_ratio) - min(seasonal_ratio) else NA_real_,
    abs_range_seats = if (n() == 12L && !anyNA(seats)) max(seats) - min(seats) else NA_real_,
    peak_month = if (n() == 12L && !anyNA(seats)) month[which.max(seats)] else NA_integer_,
    trough_month = if (n() == 12L && !anyNA(seats)) month[which.min(seats)] else NA_integer_, .groups = "drop")
}
p2_fare_mrsd <- function(fs, fc, fa) {                           # T3b, T3c (fares), T3d (fares); F3 = frozen median_real_year
  f3 <- fa |> filter(era == "DB1B") |> select(unit, year, median_real_year)
  q <- fc |> filter(era == "DB1B", computed %in% TRUE) |> mutate(year = as.integer(substr(period_q, 1, 4)), quarter = as.integer(substr(period_q, 6, 6))) |>
    select(unit, year, quarter, median_real)
  fs |> filter(era == "DB1B") |> left_join(q, by = c("unit", "year", "quarter")) |> left_join(f3, by = c("unit", "year")) |>
    group_by(unit, year) |> summarise(defined = n() == 4L && !anyNA(seasonal_ratio),
      mrsd = if (n() == 4L && !anyNA(seasonal_ratio)) median(abs(seasonal_ratio - 1)) else NA_real_,
      abs_dev_dollars = if (n() == 4L && !anyNA(median_real) && !anyNA(median_real_year)) median(abs(median_real - median_real_year)) else NA_real_,
      quarters_above_annual = if (n() == 4L && !anyNA(seasonal_ratio)) paste(sort(quarter[seasonal_ratio > 1]), collapse = "+") else NA_character_, .groups = "drop")
}
p2_defined_years <- function(df, n_per_year) {                  # structural: years with a complete set of frozen ratios (no statistic)
  df |> group_by(unit, year) |> summarise(defined = n() == n_per_year && !anyNA(seasonal_ratio), .groups = "drop")
}
p2_seas_window_value <- function(annual, unit, years, min_y, col) {   # W-e
  x <- annual[annual$unit == unit & annual$year %in% years & annual$defined %in% TRUE, , drop = FALSE]
  if (nrow(x) < min_y) NA_real_ else median(x[[col]])
}
p2_seas_window_cover <- function(annual, unit, years, min_y) {
  n <- sum(annual$unit == unit & annual$year %in% years & annual$defined %in% TRUE)
  tibble(unit = unit, years_in_window = length(years), years_defined = n, min_required = min_y, sufficient = n >= min_y)
}
p2_modal <- function(x) { x <- x[!is.na(x)]; if (!length(x)) return(NA_character_); t <- sort(table(x), decreasing = TRUE); paste(names(t)[t == max(t)], collapse = "|") }

# ----------------------------------------------------------------------------- trend (L6)
p2_theil_sen <- function(x, y) {
  ok <- !is.na(x) & !is.na(y); x <- x[ok]; y <- y[ok]
  if (length(x) < 2) return(NA_real_)
  s <- c(); for (i in seq_len(length(x) - 1)) for (j in (i + 1):length(x)) if (x[j] != x[i]) s <- c(s, (y[j] - y[i]) / (x[j] - x[i]))
  if (!length(s)) NA_real_ else median(s)
}

# ----------------------------------------------------------------------------- Q6 flags, coverage (§6)
p2_q6_flags <- function(links, cut) {
  el <- links$eligible %in% TRUE
  w1 <- el & links$largest_weight_multiplier >= cut$w1
  w2 <- el & links$top_market_share >= cut$w2
  w3 <- el & links$basket_markets < cut$w3
  w4 <- el & (links$excluded_share_p1 > cut$w4 | links$excluded_share_p2 > cut$w4)
  w1[is.na(w1)] <- FALSE; w2[is.na(w2)] <- FALSE; w3[is.na(w3)] <- FALSE; w4[is.na(w4)] <- FALSE
  u1 <- el; u2 <- el & !w2 & !w4; u3 <- u2 & !w1
  tier <- ifelse(!el, "not eligible", ifelse(w2 | w4, "weak for C2, C3", ifelse(w1, "weak for C3", ifelse(w3, "qualified", "strong"))))
  tibble(unit = links$unit, quarter = links$quarter, p1 = links$p1, p2 = links$p2, eligible = el, w1, w2, w3, w4,
         usable_c1 = u1, usable_c2 = u2, usable_c3 = u3, tier)
}
p2_q6_coverage <- function(fl, config) {                         # Q6-6
  fl |> group_by(unit) |> summarise(eligible_links = sum(eligible),
    w1_n = sum(w1), w2_n = sum(w2), w3_n = sum(w3), w4_n = sum(w4),
    strong_n = sum(tier == "strong"), qualified_n = sum(tier == "qualified"), weak_c3_n = sum(tier == "weak for C3"), weak_c2c3_n = sum(tier == "weak for C2, C3"),
    usable_c1_n = sum(usable_c1), usable_c2_n = sum(usable_c2), usable_c3_n = sum(usable_c3), .groups = "drop") |>
    mutate(across(c(w1_n:usable_c3_n), ~ ifelse(eligible_links > 0, .x / eligible_links, NA_real_), .names = "{sub('_n$', '_prop', .col)}"),
           not_usable_c2_n = eligible_links - usable_c2_n, not_usable_c3_n = eligible_links - usable_c3_n, cutoffs = config, .before = 1)
}

# ----------------------------------------------------------------------------- fixed basket: T1b, T1c, T1d (§7 H1)
P2_T1B_YEARS <- c(2011L, 2024L)
p2_t1b_spans <- function(chains, fl, unit, comp) {               # structural availability per calendar-quarter chain
  bind_rows(lapply(1:4, function(q) {
    ch <- chains[chains$unit == unit & chains$quarter == q, , drop = FALSE]
    a <- ch[ch$year == P2_T1B_YEARS[1], , drop = FALSE]; b <- ch[ch$year == P2_T1B_YEARS[2], , drop = FALSE]
    seg_ok <- nrow(a) == 1 && nrow(b) == 1 && !is.na(a$segment) && !is.na(b$segment) && a$segment == b$segment
    lk <- fl[fl$unit == unit & fl$quarter == q & as.integer(substr(fl$p2, 1, 4)) %in% (P2_T1B_YEARS[1] + 1L):P2_T1B_YEARS[2], , drop = FALSE]
    clean <- seg_ok && nrow(lk) == diff(P2_T1B_YEARS) && all(lk[[paste0("usable_", tolower(comp))]])
    reason <- if (!seg_ok) "break between endpoints or endpoint missing (S-4)" else if (!clean) paste("span not clean for", comp, "(Q6-2)") else "clean span"
    tibble(unit = unit, quarter = q, comparison = comp, same_segment = seg_ok, clean = clean, reason = reason)
  }))
}
p2_t1b_values <- function(chains, spans, comp, clean_only = TRUE) {
  col <- paste0("index_", tolower(comp))
  s <- spans[if (clean_only) spans$clean else spans$same_segment, , drop = FALSE]
  if (!nrow(s)) return(tibble(quarter = integer(), value = numeric()))
  bind_rows(lapply(seq_len(nrow(s)), function(i) {
    ch <- chains[chains$unit == s$unit[i] & chains$quarter == s$quarter[i], , drop = FALSE]
    tibble(quarter = s$quarter[i], value = ch[[col]][ch$year == P2_T1B_YEARS[2]] / ch[[col]][ch$year == P2_T1B_YEARS[1]] - 1)
  }))
}
p2_t1b_min_ok <- function(spans) sum(spans$clean) >= 2L          # §9 minimum evidence (T1b)
p2_t1c_links <- function(fl, unit, comp) {
  y <- as.integer(substr(fl$p2, 1, 4))
  fl[fl$unit == unit & y >= 2011L & y <= 2024L & fl[[paste0("usable_", tolower(comp))]], , drop = FALSE]
}
p2_t1c_min_ok <- function(lk) {                                  # §9 minimum evidence (T1c)
  y <- as.integer(substr(lk$p2, 1, 4))
  nrow(lk) >= 8L && any(y %in% 2011:2014) && any(y %in% 2015:2019) && any(y %in% 2022:2024)
}
p2_link_values <- function(links, lk, comp) {
  col <- c(C1 = "c1_observed_all", C2 = "c2_observed_common", C3 = "c3_reweighted_common")[[comp]]
  m <- merge(lk[, c("unit", "quarter", "p1", "p2")], links[, c("unit", "quarter", "p1", "p2", col)], by = c("unit", "quarter", "p1", "p2"))
  m[[col]]
}
p2_t1d <- function(links, chains, fl, unit) {                    # indicative decomposition on matched comparisons
  lk <- p2_t1c_links(fl, unit, "C3")
  v <- lapply(c(C1 = "C1", C2 = "C2", C3 = "C3"), function(k) p2_link_values(links, lk, k))
  y <- as.integer(substr(fl$p2, 1, 4)); in_rng <- fl$unit == unit & y >= 2011L & y <= 2024L & fl$eligible
  t1c <- tibble(unit = unit, source = "T1c matched links", matched = nrow(lk), unmatched = sum(in_rng) - nrow(lk),
                median_c1 = if (nrow(lk)) median(v$C1) else NA_real_, median_c2 = if (nrow(lk)) median(v$C2) else NA_real_, median_c3 = if (nrow(lk)) median(v$C3) else NA_real_,
                median_d_avail = if (nrow(lk)) median(v$C1 - v$C2) else NA_real_, median_d_mix = if (nrow(lk)) median(v$C2 - v$C3) else NA_real_)
  sp <- p2_t1b_spans(chains, fl, unit, "C3")
  cv <- lapply(c(C1 = "C1", C2 = "C2", C3 = "C3"), function(k) p2_t1b_values(chains, sp, k)$value)
  n <- sum(sp$clean)
  t1b <- tibble(unit = unit, source = "T1b matched chain spans", matched = n, unmatched = 4L - n,
                median_c1 = if (n) median(cv$C1) else NA_real_, median_c2 = if (n) median(cv$C2) else NA_real_, median_c3 = if (n) median(cv$C3) else NA_real_,
                median_d_avail = if (n) median(cv$C1 - cv$C2) else NA_real_, median_d_mix = if (n) median(cv$C2 - cv$C3) else NA_real_)
  bind_rows(t1b, t1c) |> mutate(label = "indicative; medians of differences are not additive")
}

# ----------------------------------------------------------------------------- lens statuses (§9)
p2_status_sized <- function(value, dir, small) ifelse(is.na(value), "Unavailable", ifelse(abs(value) < small, "Neutral", ifelse(sign(value) == dir, "Agree", "Disagree")))
p2_status_sign  <- function(sgn, dir) ifelse(is.na(sgn), "Unavailable", ifelse(sgn == 0, "Neutral", ifelse(sgn == dir, "Agree", "Disagree")))
p2_count_sign   <- function(n_pos, n_neg) ifelse(is.na(n_pos) | is.na(n_neg) | (n_pos + n_neg) == 0, ifelse(is.na(n_pos) | is.na(n_neg), NA_real_, 0), sign(n_pos - n_neg))  # I-1: positive vs negative links; zero-change links neutral, reported separately
p2_t1c_summary  <- function(lv) list(n = length(lv), median = if (length(lv)) median(lv) else NA_real_,
                                     pos = sum(lv > 0), neg = sum(lv < 0), zero = sum(lv == 0))
p2_lens_l1 <- function(st) if (any(st == "Disagree")) "Disagree" else if (any(st == "Agree")) "Agree" else if (any(st == "Neutral")) "Neutral" else "Unavailable"
p2_lens_majority <- function(st) {
  st <- st[st != "Unavailable"]; if (!length(st)) return("Unavailable")
  t <- table(factor(st, c("Agree", "Disagree", "Neutral"))); top <- names(t)[t == max(t)]
  if (length(top) > 1) "Neutral" else top
}

# ----------------------------------------------------------------------------- outcome procedure and rules (§9)
P2_OUTCOMES <- c("Supported", "Limited support", "Not supported", "Insufficient evidence")
p2_outcome <- function(min_ok, change, kind, det_dir, lenses, cutoff_sensitive = FALSE, rule_f = NULL) {
  if (!isTRUE(min_ok)) return(list(outcome = "Insufficient evidence", step = "1", caps = ""))
  band <- p2_band(change, kind)
  if (band == "small" || sign(change) != det_dir) return(list(outcome = "Not supported", step = "2", caps = ""))
  caps <- c(a = sum(lenses == "Disagree") >= 2, b = !any(lenses == "Agree"), c = isTRUE(cutoff_sensitive),
            d = !is.null(rule_f) && !identical(rule_f, "Agree"))
  if (any(caps)) list(outcome = "Limited support", step = "4", caps = paste(names(caps)[caps], collapse = "+")) else list(outcome = "Supported", step = "5", caps = "")
}
p2_rule_c <- function(o1, o2) {
  o <- c(o1, o2)
  if (all(o == "Insufficient evidence")) "Insufficient evidence"
  else if (all(o == "Supported")) "Supported"
  else if (any(o %in% c("Supported", "Limited support"))) "Limited support"
  else "Not supported"
}
p2_rule_h4 <- function(island, airports) {
  if (island == "Insufficient evidence") "Insufficient evidence"
  else if (island %in% c("Supported", "Limited support")) "Not supported"
  else if (any(airports == "Supported")) "Supported"
  else if (any(airports == "Limited support")) "Limited support"
  else if (all(airports == "Insufficient evidence")) "Insufficient evidence"
  else "Not supported"
}
p2_rule_h0 <- function(min_ok, change, kind, det_dir, window_det, cutoff_sensitive = FALSE, rule_f_det = FALSE) {
  if (!isTRUE(min_ok)) return("Insufficient evidence")
  if (p2_band(change, kind) != "small" && sign(change) == det_dir) return("Not supported")
  if (isTRUE(window_det) || isTRUE(cutoff_sensitive) || isTRUE(rule_f_det)) "Limited support" else "Supported"
}
p2_h0_combine <- function(o1, o2) {
  o <- c(o1, o2)
  if (all(o == "Supported")) "Supported" else if (any(o == "Not supported")) "Not supported"
  else if (all(o == "Insufficient evidence")) "Insufficient evidence" else "Limited support"
}
# Q6-5 (C2): provisional outcomes per cut-off configuration without the sensitivity condition, compared, cap applied once
p2_cutoff_sensitivity <- function(provisional) {                 # provisional: named character vector, "primary" first
  sens <- any(provisional[names(provisional) != "primary"] != provisional[["primary"]])
  final <- if (sens && provisional[["primary"]] == "Supported") "Limited support" else provisional[["primary"]]
  list(sensitive = sens, final = final, provisional = provisional)
}

# ----------------------------------------------------------------------------- stage A (structural only; §11 P2-4a)
p2_units <- function(d) { u <- sort(unique(d$p1_fare_cells$unit)); c(P2_ISLAND, setdiff(u, P2_ISLAND)) }
p2_stage_a <- function(root, out, integrity_fun = p2_integrity) {
  dir_create(out)
  integ <- integrity_fun(root); write_csv(integ, path(out, "p2a_integrity.csv"))
  if (any(integ$result != "PASS")) return(list(blocking_fail = TRUE, integrity = integ))
  d <- p2_load(root); p2_guard_fare(d$p1_fare_cells, "p1_fare_cells"); p2_guard_fare(d$p1_fixed_basket_links, "p1_fixed_basket_links")
  units <- p2_units(d); cfgs <- p2_q6_configs()
  flags <- bind_rows(lapply(names(cfgs), function(k) p2_q6_flags(d$p1_fixed_basket_links, cfgs[[k]]) |> mutate(cutoffs = k, .before = 1)))
  cover <- bind_rows(lapply(names(cfgs), function(k) p2_q6_coverage(flags[flags$cutoffs == k, -1], k)))
  segs <- d$p1_fixed_basket_chains |> filter(!is.na(segment)) |> group_by(unit, quarter, segment) |>
    summarise(reference_year = first(reference_year), first_year = min(year), last_year = max(year), linked_years = sum(link_status == "linked"), .groups = "drop") |>
    mutate(descriptive_only = linked_years < 3L)                 # S-3
  fl1 <- flags[flags$cutoffs == "primary", -1]
  spans <- bind_rows(lapply(units, function(u) bind_rows(lapply(c("C1", "C2", "C3"), function(k) p2_t1b_spans(d$p1_fixed_basket_chains, fl1, u, k)))))
  fw <- bind_rows(lapply(names(P2_FARE_WINDOWS), function(w) bind_rows(lapply(units, function(u) bind_rows(
    p2_fare_window_cover(d$p1_fare_cells, u, P2_FARE_WINDOWS[[w]], "start"), p2_fare_window_cover(d$p1_fare_cells, u, P2_FARE_WINDOWS[[w]], "end")))) |> mutate(window = w, .before = 1)))
  ca <- p2_defined_years(d$p1_capacity_seasonality, 12L)
  fm <- p2_defined_years(filter(d$p1_fare_seasonality, era == "DB1B"), 4L)
  sw <- bind_rows(
    bind_rows(lapply(names(P2_CAP_SEAS_WINDOWS), function(w) { W <- P2_CAP_SEAS_WINDOWS[[w]]; bind_rows(lapply(units, function(u) bind_rows(
      p2_seas_window_cover(ca, u, W$start, W$min_y) |> mutate(side = "start"), p2_seas_window_cover(ca, u, W$end, W$min_y) |> mutate(side = "end")))) |> mutate(measure = "T3a capacity", window = w) })),
    bind_rows(lapply(names(P2_FARE_SEAS_WINDOWS), function(w) { W <- P2_FARE_SEAS_WINDOWS[[w]]; bind_rows(lapply(units, function(u) bind_rows(
      p2_seas_window_cover(fm, u, W$start, W$min_y) |> mutate(side = "start"), p2_seas_window_cover(fm, u, W$end, W$min_y) |> mutate(side = "end")))) |> mutate(measure = "T3b fare MRSD", window = w) })))
  me <- bind_rows(lapply(units, function(u) {
    fp <- fw[fw$window == "primary" & fw$unit == u, ]; sp <- spans[spans$unit == u & spans$comparison == "C3", ]
    lk <- p2_t1c_links(fl1, u, "C3"); s3 <- sw[sw$window == "primary" & sw$unit == u, ]
    tibble(unit = u, fare_primary_structural = all(fp$sufficient), t1b_clean_chains = sum(sp$clean), t1b_min_ok = p2_t1b_min_ok(sp),
           t1c_usable_links = nrow(lk), t1c_min_ok = p2_t1c_min_ok(lk), access_primary_structural = TRUE,
           t3a_structural = all(s3$sufficient[s3$measure == "T3a capacity"]), t3b_structural = all(s3$sufficient[s3$measure == "T3b fare MRSD"]))
  }))
  f3 <- d$p1_fare_annual |> filter(era == "DB1B", annual_status == "supported", quarters_supported < 4) |> select(unit, year, quarters_supported) |> mutate(flag = "F3")
  a5 <- d$p1_access_monthly |> group_by(unit) |> summarise(a5_months = sum(performed_to_scheduled > 1, na.rm = TRUE), no_service_months = sum(month_status == "no scheduled service"), .groups = "drop")
  outs <- list(p2a_q6_flags = flags, p2a_q6_coverage = cover, p2a_segments = segs, p2a_t1b_spans = spans, p2a_fare_window_cover = fw,
               p2a_seasonality_window_cover = sw, p2a_min_evidence_structural = me, p2a_f3_flags = f3, p2a_a5_ns_flags = a5)
  for (n in names(outs)) { p2_assert_structural(outs[[n]], n); write_csv(outs[[n]], path(out, paste0(n, ".csv")), na = "") }
  p2_write_manifest(out)
  list(blocking_fail = FALSE, integrity = integ, outputs = outs)
}

# ----------------------------------------------------------------------------- stage B (§11 P2-4b)
p2_lens_h1 <- function(d, fl, unit, change, units) {             # lens statuses and rule-F lens for one fare assessment and one cut-off set
  dir <- if (is.na(change) || change == 0) 1 else sign(change); small <- p2_small("level")
  fc <- d$p1_fare_cells
  l1v <- vapply(c("two_year", "four_year"), function(w) { W <- P2_FARE_WINDOWS[[w]]
    p2_rel_change(p2_fare_window_value(fc, unit, W, "start"), p2_fare_window_value(fc, unit, W, "end"))$change }, numeric(1))
  spans <- p2_t1b_spans(d$p1_fixed_basket_chains, fl, unit, "C3"); t1b_ok <- p2_t1b_min_ok(spans)
  comp <- lapply(c(C1 = "C1", C2 = "C2", C3 = "C3"), function(k) {
    sk <- p2_t1b_spans(d$p1_fixed_basket_chains, fl, unit, k); bv <- p2_t1b_values(d$p1_fixed_basket_chains, sk, k)
    lk <- p2_t1c_links(fl, unit, k); lv <- p2_link_values(d$p1_fixed_basket_links, lk, k)
    list(t1b_ok = p2_t1b_min_ok(sk), t1b_median = if (nrow(bv)) median(bv$value) else NA_real_, t1b_chains = bv,
         t1c_ok = p2_t1c_min_ok(lk), t1c = p2_t1c_summary(lv))
  })
  src <- if (t1b_ok) "T1b" else if (comp$C3$t1c_ok) "T1c" else "none"
  comp_status <- function(k) { x <- comp[[k]]
    if (src == "T1b") { if (x$t1b_ok) p2_status_sized(x$t1b_median, dir, small) else "Unavailable" }
    else if (src == "T1c") { if (x$t1c_ok) p2_status_sign(p2_count_sign(x$t1c$pos, x$t1c$neg), dir) else "Unavailable" } else "Unavailable" }
  l2c <- vapply(c("C1", "C2", "C3"), comp_status, character(1))
  rule_f <- l2c[["C3"]]
  rule_f_det <- if (src == "T1b") isTRUE(comp$C3$t1b_median >= small) else if (src == "T1c") isTRUE(p2_count_sign(comp$C3$t1c$pos, comp$C3$t1c$neg) > 0) else FALSE   # I-2: directional (T1c has no size)
  l4 <- if (t1b_ok) p2_lens_majority(p2_status_sized(comp$C3$t1b_chains$value, dir, small)) else NA_character_
  l3 <- if (unit == P2_ISLAND) { a <- setdiff(units, P2_ISLAND)
    p2_lens_majority(vapply(a, function(u) p2_status_sized(p2_rel_change(p2_fare_window_value(fc, u, P2_FARE_WINDOWS$primary, "start"),
      p2_fare_window_value(fc, u, P2_FARE_WINDOWS$primary, "end"))$change, dir, small), character(1))) } else NA_character_
  an <- d$p1_fare_annual |> filter(unit == !!unit, era == "DB1B", annual_status == "supported", quarters_supported == 4L)   # L7 primary: without F3 years
  l6 <- p2_status_sign(sign(p2_theil_sen(an$year, an$median_real_year)), dir)
  lenses <- c(L1 = p2_lens_l1(p2_status_sized(l1v, dir, small)), L2 = p2_lens_majority(l2c), L3 = l3, L4 = l4, L6 = l6)
  list(lenses = lenses[!is.na(lenses)], rule_f = rule_f, rule_f_source = src, rule_f_det = rule_f_det,
       window_det = any(l1v >= small & !is.na(l1v) & sign(l1v) == 1 & abs(l1v) >= small), comp = comp, l1_values = l1v)
}
p2_h1_assess <- function(d, cfgs, unit, units) {
  fc <- d$p1_fare_cells; W <- P2_FARE_WINDOWS$primary
  s <- p2_fare_window_value(fc, unit, W, "start"); e <- p2_fare_window_value(fc, unit, W, "end"); rc <- p2_rel_change(s, e)
  min_ok <- all(c(p2_fare_window_cover(fc, unit, W, "start")$sufficient, p2_fare_window_cover(fc, unit, W, "end")$sufficient)) && !rc$wf_insufficient
  per <- lapply(cfgs, function(cut) { fl <- p2_q6_flags(d$p1_fixed_basket_links, cut); ln <- p2_lens_h1(d, fl, unit, rc$change, units)
    list(ln = ln, prov = p2_outcome(min_ok, rc$change, "level", 1, ln$lenses, FALSE, ln$rule_f)$outcome,
         prov_h0 = p2_rule_h0(min_ok, rc$change, "level", 1, ln$window_det, FALSE, ln$rule_f_det)) })
  cs <- p2_cutoff_sensitivity(vapply(per, `[[`, character(1), "prov")); cs0 <- p2_cutoff_sensitivity(vapply(per, `[[`, character(1), "prov_h0"))
  p <- per$primary
  list(row = tibble(hypothesis = "H1", dimension = "price", unit = unit, measure = "T1a F1 window median", start_value = s, end_value = e,
                    change = rc$change, wf_status = rc$wf_status, band = p2_band(rc$change, "level"), direction = sign(rc$change), minimum_evidence_met = min_ok,
                    L1 = unname(p$ln$lenses["L1"]), L2 = unname(p$ln$lenses["L2"]), L3 = unname(p$ln$lenses["L3"]), L4 = unname(p$ln$lenses["L4"]), L6 = unname(p$ln$lenses["L6"]),
                    rule_f_source = p$ln$rule_f_source, rule_f = p$ln$rule_f, cutoff_sensitive = cs$sensitive,
                    provisional = paste(names(cs$provisional), cs$provisional, sep = ": ", collapse = "; "), outcome = cs$final),
       h0 = tibble(hypothesis = "H0", dimension = "price", unit = unit, measure = "T1a", cutoff_sensitive = cs0$sensitive,
                   provisional = paste(names(cs0$provisional), cs0$provisional, sep = ": ", collapse = "; "), outcome = cs0$final),
       prov = vapply(per, `[[`, character(1), "prov"), lens = p$ln)
}
p2_simple_assess <- function(hyp, dimension, unit, units, measure, kind, det_dir, start, end, l1_pairs, l3_changes, ts_x, ts_y, min_struct = TRUE) {
  rc <- p2_rel_change(start, end); min_ok <- isTRUE(min_struct) && !rc$wf_insufficient
  dir <- if (is.na(rc$change) || rc$change == 0) det_dir else sign(rc$change); small <- p2_small(kind)
  l1v <- vapply(l1_pairs, function(p) p2_rel_change(p[1], p[2])$change, numeric(1))
  l1 <- p2_lens_l1(p2_status_sized(l1v, dir, small))
  l3 <- if (unit == P2_ISLAND) p2_lens_majority(p2_status_sized(l3_changes, dir, small)) else NA_character_
  l6 <- p2_status_sign(sign(p2_theil_sen(ts_x, ts_y)), dir)
  lenses <- c(L1 = l1, L3 = l3, L6 = l6); lenses <- lenses[!is.na(lenses)]
  o <- p2_outcome(min_ok, rc$change, kind, det_dir, lenses)
  wdet <- any(!is.na(l1v) & sign(l1v) == det_dir & abs(l1v) >= small)
  list(row = tibble(hypothesis = hyp, dimension = dimension, unit = unit, measure = measure, start_value = start, end_value = end,
                    change = rc$change, wf_status = rc$wf_status, band = p2_band(rc$change, kind), direction = sign(rc$change), minimum_evidence_met = min_ok,
                    L1 = l1, L2 = NA_character_, L3 = unname(lenses["L3"]), L4 = NA_character_, L6 = l6, rule_f_source = NA_character_, rule_f = NA_character_,
                    cutoff_sensitive = FALSE, provisional = o$outcome, outcome = o$outcome),
       h0 = p2_rule_h0(min_ok, rc$change, kind, det_dir, wdet), outcome = o$outcome)
}
p2_stage_b <- function(root, out, integrity_fun = p2_integrity) {
  dir_create(out)
  integ <- integrity_fun(root); write_csv(integ, path(out, "p2b_integrity.csv"))
  if (any(integ$result != "PASS")) return(list(blocking_fail = TRUE, integrity = integ))
  d <- p2_load(root); p2_guard_fare(d$p1_fare_cells, "p1_fare_cells"); p2_guard_fare(d$p1_fixed_basket_links, "p1_fixed_basket_links")
  p2_guard_fare(d$p1_fixed_basket_chains, "p1_fixed_basket_chains"); p2_guard_fare(d$p1_fare_annual, "p1_fare_annual"); p2_guard_fare(d$p1_fare_seasonality, "p1_fare_seasonality")
  units <- p2_units(d); cfgs <- p2_q6_configs(); am <- d$p1_access_monthly
  # H1 (with H0 price)
  h1 <- lapply(units, function(u) p2_h1_assess(d, cfgs, u, units)); names(h1) <- units
  # H2: T2a seats, T2b nonstop origins (det dir: decrease)
  acc <- function(u, measure, label) {
    W <- P2_ACCESS_WINDOWS
    v <- function(ww, side, uu = u) p2_access_window_value(am, uu, W[[ww]][[side]], measure)
    l3 <- vapply(setdiff(units, P2_ISLAND), function(a) p2_rel_change(v("primary", "start", a), v("primary", "end", a))$change, numeric(1))
    yrs <- 2010:2025; ann <- p2_access_year(am, u, yrs, measure)
    p2_simple_assess("H2", "access", u, units, label, "level", -1, v("primary", "start"), v("primary", "end"),
                     list(c(v("two_year", "start"), v("two_year", "end")), c(v("four_year", "start"), v("four_year", "end"))), l3, yrs, ann)
  }
  h2 <- lapply(units, function(u) list(a = acc(u, "seats", "T2a seats"), b = acc(u, "nonstop_origins", "T2b nonstop origins"))); names(h2) <- units
  # H3: T3a capacity relative amplitude, T3b fare MRSD (det dir: increase)
  ca <- p2_cap_amplitude(d$p1_capacity_seasonality); fm <- p2_fare_mrsd(d$p1_fare_seasonality, d$p1_fare_cells, d$p1_fare_annual)
  seas <- function(u, annual, col, WW, label) {
    v <- function(ww, side, uu = u) p2_seas_window_value(annual, uu, WW[[ww]][[side]], WW[[ww]]$min_y, col)
    cov_ok <- all(p2_seas_window_cover(annual, u, WW$primary$start, WW$primary$min_y)$sufficient, p2_seas_window_cover(annual, u, WW$primary$end, WW$primary$min_y)$sufficient)
    l3 <- vapply(setdiff(units, P2_ISLAND), function(a) p2_rel_change(v("primary", "start", a), v("primary", "end", a))$change, numeric(1))
    an <- annual[annual$unit == u & annual$defined %in% TRUE, ]
    p2_simple_assess("H3", "seasonality", u, units, label, "amplitude", 1, v("primary", "start"), v("primary", "end"),
                     list(c(v("two_year", "start"), v("two_year", "end")), c(v("four_year", "start"), v("four_year", "end"))), l3, an$year, an[[col]], cov_ok)
  }
  h3 <- lapply(units, function(u) list(a = seas(u, ca, "amplitude", P2_CAP_SEAS_WINDOWS, "T3a capacity relative amplitude"),
                                       b = seas(u, fm, "mrsd", P2_FARE_SEAS_WINDOWS, "T3b fare MRSD"))); names(h3) <- units
  assess <- bind_rows(c(lapply(h1, `[[`, "row"), unlist(lapply(h2, function(x) list(x$a$row, x$b$row)), recursive = FALSE),
                        unlist(lapply(h3, function(x) list(x$a$row, x$b$row)), recursive = FALSE)))
  p2_assert_r8(assess, "p2b_assessments")
  # Combined outcomes: rule C (H2, H3), H4 (price with Q6-5; access), H0
  comb <- bind_rows(
    bind_rows(lapply(units, function(u) tibble(hypothesis = "H1", dimension = "price", unit = u, outcome = h1[[u]]$row$outcome, rule = "steps 1-5, rule F, Q6-5"))),
    bind_rows(lapply(units, function(u) tibble(hypothesis = "H2", dimension = "access", unit = u, outcome = p2_rule_c(h2[[u]]$a$outcome, h2[[u]]$b$outcome), rule = "rule C"))),
    bind_rows(lapply(units, function(u) tibble(hypothesis = "H3", dimension = "seasonality", unit = u, outcome = p2_rule_c(h3[[u]]$a$outcome, h3[[u]]$b$outcome), rule = "rule C"))))
  ap <- setdiff(units, P2_ISLAND)
  h4p_prov <- vapply(names(cfgs), function(k) p2_rule_h4(h1[[P2_ISLAND]]$prov[[k]], vapply(ap, function(a) h1[[a]]$prov[[k]], character(1))), character(1))
  h4p <- p2_cutoff_sensitivity(h4p_prov)
  acc_c <- function(u) comb$outcome[comb$hypothesis == "H2" & comb$unit == u]
  comb <- bind_rows(comb,
    tibble(hypothesis = "H4", dimension = "price", unit = "airports vs island-wide", outcome = h4p$final, rule = paste0("rule H4, Q6-5 (cut-off sensitive: ", h4p$sensitive, ")")),
    tibble(hypothesis = "H4", dimension = "access", unit = "airports vs island-wide", outcome = p2_rule_h4(acc_c(P2_ISLAND), vapply(ap, acc_c, character(1))), rule = "rule H4 (rule C per unit)"),
    bind_rows(lapply(units, function(u) bind_rows(
      tibble(hypothesis = "H0", dimension = "price", unit = u, outcome = h1[[u]]$h0$outcome, rule = "rule H0, Q6-5"),
      tibble(hypothesis = "H0", dimension = "access", unit = u, outcome = p2_h0_combine(h2[[u]]$a$h0, h2[[u]]$b$h0), rule = "rule H0, co-primaries"),
      tibble(hypothesis = "H0", dimension = "seasonality", unit = u, outcome = p2_h0_combine(h3[[u]]$a$h0, h3[[u]]$b$h0), rule = "rule H0, co-primaries")))))
  # Secondary and descriptive (not in outcomes): T2c, T2d, T1b/T1c detail, T1d, T3c-T3e, fare-aligned access, Q6 coverage
  sec <- bind_rows(lapply(units, function(u) { W <- P2_ACCESS_WINDOWS$primary
    s <- p2_access_window_value(am, u, W$start, "departures_performed"); e <- p2_access_window_value(am, u, W$end, "departures_performed"); rc <- p2_rel_change(s, e)
    tibble(unit = u, measure = c("T2c departures performed", "T2d no-service months"), start_value = c(s, p2_no_service_months(am, u, W$start)),
           end_value = c(e, p2_no_service_months(am, u, W$end)), change = c(rc$change, NA), band = c(p2_band(rc$change, "level"), NA), role = "secondary; not in any outcome") }))
  fb <- bind_rows(lapply(units, function(u) { ln <- h1[[u]]$lens
    bind_rows(lapply(c("C1", "C2", "C3"), function(k) { x <- ln$comp[[k]]
      tibble(unit = u, comparison = k, t1b_minimum_met = x$t1b_ok, t1b_chains = nrow(x$t1b_chains), t1b_median = x$t1b_median, t1c_minimum_met = x$t1c_ok, t1c_links = x$t1c$n,
             t1c_median = x$t1c$median, t1c_positive = x$t1c$pos, t1c_negative = x$t1c$neg, t1c_zero = x$t1c$zero) })) }))
  t1d <- bind_rows(lapply(units, function(u) p2_t1d(d$p1_fixed_basket_links, d$p1_fixed_basket_chains, p2_q6_flags(d$p1_fixed_basket_links, P2_Q6_PRIMARY), u)))
  t3e <- d$p1_fare_seasonality |> filter(era == "DB1B") |> inner_join(bind_rows(lapply(names(P2_FARE_SEAS_WINDOWS), function(w) bind_rows(
           tibble(window = w, side = "start", year = P2_FARE_SEAS_WINDOWS[[w]]$start), tibble(window = w, side = "end", year = P2_FARE_SEAS_WINDOWS[[w]]$end)))),
           by = "year", relationship = "many-to-many") |> group_by(window, side, unit, quarter) |> summarise(window_median_s2 = median(seasonal_ratio), .groups = "drop")
  comp_h3 <- bind_rows(lapply(units, function(u) bind_rows(lapply(c("start", "end"), function(sd) {
    yc <- P2_CAP_SEAS_WINDOWS$primary[[sd]]; yf <- P2_FARE_SEAS_WINDOWS$primary[[sd]]
    x <- ca[ca$unit == u & ca$year %in% yc & ca$defined, ]; y <- fm[fm$unit == u & fm$year %in% yf & fm$defined, ]
    tibble(unit = u, side = sd, cap_abs_range_seats_median = if (nrow(x)) median(x$abs_range_seats) else NA_real_, cap_modal_peak_month = p2_modal(x$peak_month),
           cap_modal_trough_month = p2_modal(x$trough_month), fare_abs_dev_dollars_median = if (nrow(y)) median(y$abs_dev_dollars) else NA_real_,
           fare_modal_quarters_above_annual = p2_modal(y$quarters_above_annual)) }))))
  aligned <- bind_rows(lapply(units, function(u) bind_rows(lapply(c("seats", "nonstop_origins"), function(m) {
    s <- p2_access_aligned_value(am, u, P2_FARE_ALIGNED_ACCESS$start, m); e <- p2_access_aligned_value(am, u, P2_FARE_ALIGNED_ACCESS$end, m); rc <- p2_rel_change(s, e)
    tibble(unit = u, measure = m, window = "fare-aligned (juxtaposition only)", start_value = s, end_value = e, change = rc$change, band = p2_band(rc$change, "level")) }))))
  cover <- bind_rows(lapply(names(cfgs), function(k) p2_q6_coverage(p2_q6_flags(d$p1_fixed_basket_links, cfgs[[k]]), k)))
  expl <- p2_exploratory(d, units); sens <- p2_descriptive_sensitivities(d, assess, ca, fm, units)
  outs <- c(list(p2b_assessments = assess, p2b_outcomes = comb, p2b_secondary = sec, p2b_fixed_basket = fb, p2b_t1d = t1d, p2b_t3e_quarterly_ratios = t3e,
               p2b_h3_companions = comp_h3, p2b_fare_aligned_access = aligned, p2b_q6_coverage = cover, p2b_disclosures = P2_DISCLOSURES), sens)
  for (n in c("p2b_assessments", "p2b_fixed_basket", "p2b_t1d", "p2b_t3e_quarterly_ratios", "p2b_sens_l5_spans", "p2b_segment_spans")) p2_assert_r8(outs[[n]], n)
  for (n in names(outs)) write_csv(outs[[n]], path(out, paste0(n, ".csv")), na = "")
  for (n in names(expl)) write_csv(expl[[n]], path(out, paste0(n, ".csv")), na = "")
  p2_write_manifest(out)
  list(blocking_fail = FALSE, integrity = integ, outputs = outs, exploratory = expl)
}

# ----------------------------------------------------------------------------- descriptive sensitivities (§8 L5, L6, L7; S-4) and disclosures (G6)
p2_annual_series <- function(d, ca, fm, hyp, unit, measure, with_f3 = FALSE) {
  if (hyp == "H1") { a <- d$p1_fare_annual |> filter(unit == !!unit, era == "DB1B", annual_status == "supported", with_f3 | quarters_supported == 4L)
    return(list(x = a$year, y = a$median_real_year)) }
  if (hyp == "H2") { yrs <- 2010:2025; m <- if (grepl("T2a", measure)) "seats" else "nonstop_origins"
    return(list(x = yrs, y = p2_access_year(d$p1_access_monthly, unit, yrs, m))) }
  a <- if (grepl("T3a", measure)) ca else fm; col <- if (grepl("T3a", measure)) "amplitude" else "mrsd"
  a <- a[a$unit == unit & a$defined %in% TRUE, ]; list(x = a$year, y = a[[col]])
}
p2_descriptive_sensitivities <- function(d, assess, ca, fm, units) {
  ts_sign <- function(s, drop = integer()) { k <- !(s$x %in% drop); sign(p2_theil_sen(s$x[k], s$y[k])) }
  l6 <- bind_rows(lapply(seq_len(nrow(assess)), function(i) { r <- assess[i, ]; s <- p2_annual_series(d, ca, fm, r$hypothesis, r$unit, r$measure)
    tibble(hypothesis = r$hypothesis, unit = r$unit, measure = r$measure, lens = "L6 trend sign",
           variant = c("primary run (incl. 2020-2021)", "sensitivity: without 2020-2021"), slope_sign = c(ts_sign(s), ts_sign(s, 2020:2021))) }))
  l7 <- bind_rows(lapply(units, function(u) { s <- p2_annual_series(d, ca, fm, "H1", u, "T1a", with_f3 = TRUE)
    tibble(hypothesis = "H1", unit = u, measure = "T1a F1 window median", lens = "L7 F3 years", variant = "with F3 years (descriptive)", slope_sign = ts_sign(s)) }))
  fl <- p2_q6_flags(d$p1_fixed_basket_links, P2_Q6_PRIMARY)
  l5 <- bind_rows(lapply(units, function(u) { sp <- p2_t1b_spans(d$p1_fixed_basket_chains, fl, u, "C3")
    cl <- p2_t1b_values(d$p1_fixed_basket_chains, sp, "C3", TRUE); al <- p2_t1b_values(d$p1_fixed_basket_chains, sp, "C3", FALSE)
    tibble(unit = u, lens = "L5 spans (primary cut-offs)", variant = c("clean spans", "all spans in one segment"), chains = c(nrow(cl), nrow(al)),
           median_c3_cumulative = c(if (nrow(cl)) median(cl$value) else NA_real_, if (nrow(al)) median(al$value) else NA_real_)) }))
  seg <- d$p1_fixed_basket_chains |> filter(!is.na(segment)) |> group_by(unit, quarter, segment) |> arrange(year, .by_group = TRUE) |>
    summarise(first_year = first(year), last_year = last(year), linked_years = sum(link_status == "linked"),
              c3_within_segment = last(index_c3) / first(index_c3) - 1, .groups = "drop") |>
    mutate(role = ifelse(linked_years < 3L, "descriptive only (S-3)", "within-segment span (descriptive, S-4)"))
  list(p2b_sens_l6_l7 = bind_rows(l6, l7), p2b_sens_l5_spans = l5, p2b_segment_spans = seg)
}
P2_DISCLOSURES <- tibble(
  id = c("K2", "K4", "F3", "A5", "NS", "N3", "O1", "D1", "TAILS", "PANDEMIC", "AIRLINES", "ROBUSTNESS"),
  disclosure = c("Fare results cover the DB1B era 2010Q1-2025Q2 only; no fare statement after 2025Q2; no cross-era series",
                 "BQN 2020 annual fallback (from 2020Q1 almost entirely)",
                 "Annual values from fewer than four supported quarters (BQN, PSE 2020: 1; 2021: 3); excluded from primary annual analyses (L7)",
                 "Performed > scheduled departures in some airport-months: an operations diagnostic, not demand",
                 "No-service months: secondary descriptive evidence (T2d); never change an outcome",
                 "DB1C readiness counts depend on the provisional V_Yield screen; not used in Phase 2",
                 "DB1B quarter date anchor (O1)",
                 "T-100 source completeness not verified (D1)",
                 "Extreme upper-tail fares exist (tails F1-F6); medians have an expected, not demonstrated, limited sensitivity to them",
                 "2020-2021 excluded from primary endpoint windows only; included in the L6 primary run, the four-year fare end window and E2",
                 "No individual airline results",
                 "Evidence outcomes are descriptive assessments, not significance or equivalence tests; lenses reuse the same observations"),
  applies_to = c("H1, H4-price, H0-price, H3-fare", "H1, H4-price", "H1, H4-price (annual)", "H2, H4-access", "H2, H4-access", "none (not used)", "fare results",
                 "H2, H3-capacity, H4-access", "fare results", "all", "all", "all"))

# ----------------------------------------------------------------------------- exploratory (§10; separate files, labelled, never in outcomes)
p2_exploratory <- function(d, units) {
  W <- P2_FARE_WINDOWS$primary; mf <- d$p1_market_fares |> filter(era == "DB1B", status == "supported")
  side_val <- function(qs) mf |> filter(period_q %in% qs) |> group_by(origin, dest) |> summarise(n = n(), v = median(median_real), .groups = "drop")
  a <- side_val(q_seq(W$start[1], W$start[2])); b <- side_val(q_seq(W$end[1], W$end[2]))
  e1 <- inner_join(a, b, by = c("origin", "dest"), suffix = c("_start", "_end")) |>
    mutate(change = v_end / v_start - 1, direction = sign(change), thin = n_start < 9 | n_end < 9) |>
    transmute(origin, dest, quarters_start = n_start, quarters_end = n_end, change, direction, thin, label = P2_EXPLORATORY)
  am <- d$p1_access_monthly |> mutate(year = as.integer(substr(month, 1, 4)), mo = substr(month, 6, 7))
  base <- function(y) am |> filter(year == y) |> select(unit, mo, base_seats = seats)
  fc <- d$p1_fare_cells |> filter(era == "DB1B", computed %in% TRUE)
  e2_cap <- bind_rows(
    am |> filter(month >= "2017-09", month <= "2019-12") |> left_join(base(2016), by = c("unit", "mo")) |> mutate(event = "Hurricane Maria (base 2016)"),
    am |> filter(month >= "2020-03", month <= "2023-12") |> left_join(base(2019), by = c("unit", "mo")) |> mutate(event = "COVID (base 2019)")) |>
    transmute(event, unit, period = month, measure = "seats (monthly, T-100)", ratio_to_base = ifelse(base_seats > 0, seats / base_seats, NA_real_))
  fq <- fc |> transmute(unit, period_q, y = as.integer(substr(period_q, 1, 4)), q = substr(period_q, 6, 6), median_real)   # quarterly DB1B F1 (§10 E2)
  fbase <- function(y0) fq |> filter(y == y0) |> select(unit, q, base_fare = median_real)
  e2_fare <- bind_rows(
    fq |> filter(period_q %in% q_seq("2017Q3", "2019Q4")) |> left_join(fbase(2016), by = c("unit", "q")) |> mutate(event = "Hurricane Maria (base 2016)"),
    fq |> filter(period_q %in% q_seq("2020Q1", "2023Q4")) |> left_join(fbase(2019), by = c("unit", "q")) |> mutate(event = "COVID (base 2019)")) |>
    transmute(event, unit, period = period_q, measure = "F1 median real fare (quarterly, DB1B)", ratio_to_base = median_real / base_fare)
  e2 <- bind_rows(e2_cap, e2_fare) |> mutate(label = P2_EXPLORATORY)
  e3 <- am |> filter(year %in% c(2023:2026), as.integer(mo) <= 9) |> group_by(unit, year) |> summarise(seats_jan_sep = sum(seats), .groups = "drop") |> mutate(label = P2_EXPLORATORY)
  e4 <- bind_rows(lapply(c("start", "end"), function(sd) fc |> filter(period_q %in% q_seq(W[[sd]][1], W[[sd]][2])) |> group_by(unit) |>
    summarise(iqr_ratio_median = median(iqr_ratio), nonstop_share_median = median(nonstop_share), .groups = "drop") |> mutate(side = sd))) |> mutate(label = P2_EXPLORATORY)
  list(p2x_e1_market_fares = e1, p2x_e2_shock_recovery = e2, p2x_e3_latest_access = e3, p2x_e4_dispersion_nonstop = e4)
}

# ----------------------------------------------------------------------------- manifest and reproducibility (G7)
p2_write_manifest <- function(out) {
  f <- setdiff(dir_ls(out, glob = "*.csv"), path(out, "p2_manifest.csv"))
  write_csv(tibble(file = path_file(f), rows = vapply(f, function(x) length(readLines(x, warn = FALSE)) - 1L, integer(1)), md5 = unname(tools::md5sum(f))), path(out, "p2_manifest.csv"))
}
p2_repro <- function(a, b) {
  ma <- read_csv(path(a, "p2_manifest.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
  mb <- read_csv(path(b, "p2_manifest.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
  ok <- nrow(ma) > 0 && identical(ma$file, mb$file) && identical(ma$md5, mb$md5) && identical(ma$rows, mb$rows)
  list(ok = ok, files = nrow(ma))
}
