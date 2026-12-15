# =============================================================================
# PGH · Phase 5 diagnostic extension DX — functions
# -----------------------------------------------------------------------------
# Pre-specification (frozen): decisions/2026-12-13_phase5_diagnostic_addendum_DX.md
# Section references (§) are to that addendum; I-DX-n are its implementation
# readings (§7). Reuses the frozen Phase 2 functions (windows, W-f, bands, Q6,
# T1c, amplitude, MRSD, Theil-Sen) and the canonical weighted quantile, so no
# definition is re-implemented. DX is diagnostic / exploratory: nothing here
# feeds an H0-H4 outcome. R8: fare summaries are medians or passenger-weighted
# medians of frozen medians or ratios; no mean, maximum or minimum of a fare
# quantity. Seats are not a fare quantity.
# =============================================================================

if (!exists("p2_band")) stop("Source R/functions/p2_tests.R before p5_dx.R")
if (!exists("wmedian")) stop("Source R/functions/wquantile.R before p5_dx.R")

P5_DX_ADDENDUM <- "decisions/2026-12-13_phase5_diagnostic_addendum_DX.md"
P5_FARE_WIN    <- P2_FARE_WINDOWS$primary                       # 2010Q1-2012Q4 vs 2022Q3-2025Q2
P5_SMALL_LEVEL <- p2_small("level")                             # 0.05
P5_ELIG <- list(primary = list(min_q = 6L, all_cq = TRUE),      # §2 primary eligibility
                strict  = list(min_q = 9L, all_cq = TRUE),      # V4
                loose   = list(min_q = 1L, all_cq = FALSE))     # V5 = E1 rule (I-DX-3)
P5_MAINLAND <- c(state.abb, "DC")

# ============================================================================= DX1 · route reconciliation (§2)

#' Market window table: one row per (origin, dest) market of a unit.
#' Window median = median of the market's supported quarterly medians (I-DX-2);
#' pax = sampled passengers over all window quarters, all statuses (weight).
p5_market_windows <- function(mf, unit, win = P5_FARE_WIN) {
  d <- mf[mf$era == "DB1B", , drop = FALSE]
  if (unit != P2_ISLAND) d <- d[d$dest == unit, , drop = FALSE]
  side <- function(s) {
    qs <- q_seq(win[[s]][1], win[[s]][2])
    d[d$period_q %in% qs, , drop = FALSE] |> group_by(origin, dest) |>
      summarise(pax = sum(sampled_pax, na.rm = TRUE),
                n_sup = sum(status == "supported"),
                all_cq = all(tabulate(as.integer(substr(period_q[status == "supported"], 6, 6)), 4) >= 1),
                median = if (any(status == "supported")) median(median_real[status == "supported"]) else NA_real_,
                .groups = "drop") |>
      rename_with(~ paste0(.x, "_", s), -c(origin, dest))
  }
  full_join(side("start"), side("end"), by = c("origin", "dest")) |>
    mutate(across(c(pax_start, pax_end, n_sup_start, n_sup_end), ~ coalesce(.x, 0)),
           across(c(all_cq_start, all_cq_end), ~ coalesce(.x, FALSE)),
           ratio = ifelse(!is.na(median_start) & !is.na(median_end) & median_start > 0, median_end / median_start - 1, NA_real_),
           unit = unit, .before = 1)
}

p5_eligible <- function(mw, rule) {
  r <- P5_ELIG[[rule]]
  ok <- mw$n_sup_start >= r$min_q & mw$n_sup_end >= r$min_q & !is.na(mw$ratio)
  if (r$all_cq) ok <- ok & mw$all_cq_start & mw$all_cq_end
  ok
}

#' Summary of market ratios: weight = "start" (DX1-P, Laspeyres-type), "end" (V1), "none" (V2).
p5_dx1_summary <- function(mw, elig, weight = c("start", "end", "none")) {
  weight <- match.arg(weight); x <- mw[elig, , drop = FALSE]
  ch <- if (!nrow(x)) NA_real_ else if (weight == "none") median(x$ratio)
        else wmedian(x$ratio, if (weight == "start") x$pax_start else x$pax_end)
  tibble(markets = nrow(x), weight = weight, change = ch, band = p2_band(ch, "level"),
         markets_lower = sum(x$ratio < 0), markets_higher = sum(x$ratio > 0), markets_unchanged = sum(x$ratio == 0))
}

#' [C1] Cohort coverage relative to the eligible baseline population (primary: p1_fare_cells sampled_pax
#' of the unit in the window quarters); secondary: all market rows of the unit in the window.
p5_dx1_coverage <- function(mw, elig, fc, mf, unit, win = P5_FARE_WIN) {
  bind_rows(lapply(c("start", "end"), function(s) {
    qs <- q_seq(win[[s]][1], win[[s]][2])
    cohort <- sum(mw[[paste0("pax_", s)]][elig])
    base <- sum(fc$sampled_pax[fc$unit == unit & fc$era == "DB1B" & fc$period_q %in% qs], na.rm = TRUE)
    m <- mf[mf$era == "DB1B" & mf$period_q %in% qs, , drop = FALSE]; if (unit != P2_ISLAND) m <- m[m$dest == unit, , drop = FALSE]
    allm <- sum(m$sampled_pax, na.rm = TRUE)
    tibble(unit = unit, side = s, cohort_pax = cohort, baseline_pax = base, all_market_pax = allm,
           coverage_primary = if (base > 0) cohort / base else NA_real_, coverage_secondary = if (allm > 0) cohort / allm else NA_real_)
  }))
}

#' E1 reproduction (I-DX-3): loose rule, unweighted direction counts.
p5_e1_check <- function(mw, e1) {
  x <- mw[p5_eligible(mw, "loose"), , drop = FALSE]
  tibble(dx_markets = nrow(x), dx_lower = sum(x$ratio < 0), e1_markets = nrow(e1), e1_lower = sum(e1$direction == -1),
         reproduced = nrow(x) == nrow(e1) && sum(x$ratio < 0) == sum(e1$direction == -1))
}

#' T1c C3 variants (I-DX-4): frozen Q6 primary usability; filter = "all" (frozen T1c), "no_pandemic" (V6), "window_years" (V7).
p5_t1c_variant <- function(links, unit, filter = c("all", "no_pandemic", "window_years")) {
  filter <- match.arg(filter)
  fl <- p2_q6_flags(links, P2_Q6_PRIMARY)
  lk <- p2_t1c_links(fl, unit, "C3")
  y1 <- as.integer(substr(lk$p1, 1, 4)); y2 <- as.integer(substr(lk$p2, 1, 4))
  keep <- switch(filter, all = rep(TRUE, nrow(lk)), no_pandemic = !(y1 %in% 2020:2021 | y2 %in% 2020:2021),
                 window_years = y2 %in% c(2011L, 2012L, 2023L, 2024L))
  lk <- lk[keep, , drop = FALSE]
  s <- p2_t1c_summary(p2_link_values(links, lk, "C3"))
  tibble(unit = unit, variant = filter, links = s$n, median_link_change = s$median, links_up = s$pos, links_down = s$neg, links_zero = s$zero)
}

#' §2 classification (fixed in advance). `variants`: named changes V1..V5; coverage: primary, both windows.
p5_dx1_classify <- function(primary, variants, cov_start, cov_end, markets, small = P5_SMALL_LEVEL) {
  if (is.na(primary) || markets < 10 || is.na(cov_start) || is.na(cov_end) || min(cov_start, cov_end) < 0.25) return("insufficient")
  if (primary > -small) return("contradicts")
  v_agree <- !is.na(variants) & variants <= -small
  if (all(v_agree) && min(cov_start, cov_end) >= 0.50) "confirms" else "qualifies"
}

# ============================================================================= DX2 · seasonality (§3)

#' DX2a persistence for one unit. `annual`: data frame with unit, year, defined and the column `col`.
#' Persistent iff slope sign = frozen L6 sign, every leave-one-out change in the primary band,
#' and post-2021 years above the start-window median in >= `post_min` of `post_years` (I-DX-1).
p5_dx2a <- function(annual, unit, col, start, end, min_y, post_years, post_min, frozen_sign, measure) {
  a <- annual[annual$unit == unit & annual$defined %in% TRUE, , drop = FALSE]
  s0 <- p2_seas_window_value(annual, unit, start, min_y, col); e0 <- p2_seas_window_value(annual, unit, end, min_y, col)
  rc <- p2_rel_change(s0, e0); band0 <- p2_band(rc$change, "amplitude")
  loo <- bind_rows(lapply(c(start, end), function(y) {
    s <- p2_seas_window_value(annual, unit, setdiff(start, y), min_y, col); e <- p2_seas_window_value(annual, unit, setdiff(end, y), min_y, col)
    r <- p2_rel_change(s, e); tibble(dropped_year = y, change = r$change, band = p2_band(r$change, "amplitude"))
  }))
  slope <- p2_theil_sen(a$year, a[[col]])
  post_above <- sum(a$year %in% post_years & a[[col]] > s0)
  persistent <- isTRUE(sign(slope) == frozen_sign) && all(!is.na(loo$band) & loo$band == band0) && post_above >= post_min
  list(summary = tibble(unit = unit, measure = measure, start_value = s0, end_value = e0, change = rc$change, band = band0,
                        theil_sen_slope_pp_per_year = slope * 100, frozen_l6_sign = frozen_sign,
                        loo_change_low = suppressWarnings(min(loo$change)), loo_change_high = suppressWarnings(max(loo$change)),
                        loo_all_same_band = all(!is.na(loo$band) & loo$band == band0),
                        post_years_above_start = post_above, post_years = length(post_years), post_years_required = post_min,
                        classification = if (persistent) "persistent" else "unstable"),
       loo = mutate(loo, unit = unit, measure = measure, .before = 1),
       annual = a |> transmute(unit, measure = measure, year, value = .data[[col]]))
}

#' DX2b absolute vs relative capacity by calendar month (I-DX-5).
p5_dx2b <- function(cs, unit, start = 2010:2012, end = 2023:2025) {
  d <- cs[cs$unit == unit, , drop = FALSE]
  d$month <- as.integer(d$month)                                 # p2_read keeps `month` as text; month labels need integers
  m <- d |> group_by(month) |> summarise(
    share_start = median(seasonal_ratio[year %in% start]), share_end = median(seasonal_ratio[year %in% end]),
    seats_start = median(seats[year %in% start]), seats_end = median(seats[year %in% end]),
    years_start = sum(year %in% start), years_end = sum(year %in% end), .groups = "drop") |> arrange(month)
  m$seats_change <- p2_rel_change(m$seats_start, m$seats_end)$change
  m$seats_abs_change <- m$seats_end - m$seats_start
  o <- order(m$share_start, m$month)
  m$group <- "other"; m$group[o[1:3]] <- "lean"; m$group[rev(o)[1:3]] <- "peak"
  g <- function(k) m[m$group == k, , drop = FALSE]
  every_gained <- all(m$seats_change > 0)
  lean_lost <- g("lean")$month[g("lean")$seats_change < 0]
  wording <- if (every_gained) "Every month had more scheduled seats; the lean months gained less than the busy months."
             else if (length(lean_lost)) paste0("In ", paste(month.name[lean_lost], collapse = ", "), ", airlines scheduled fewer seats than in 2010-12.")
             else "Not every month gained seats, but no lean month lost seats: see the month table (no pre-specified wording applies)."
  if (every_gained && median(g("lean")$seats_change) >= median(g("peak")$seats_change))
    wording <- "Every month had more scheduled seats; the lean months did not gain less than the busy months (pre-specified wording does not apply)."
  list(months = mutate(m, unit = unit, .before = 1),
       summary = tibble(unit = unit, lean_months = paste(month.abb[g("lean")$month], collapse = "+"), peak_months = paste(month.abb[g("peak")$month], collapse = "+"),
                        lean_median_change = median(g("lean")$seats_change), peak_median_change = median(g("peak")$seats_change),
                        lean_abs_change = sum(g("lean")$seats_abs_change), peak_abs_change = sum(g("peak")$seats_abs_change),
                        every_month_gained = every_gained, lean_months_lost = paste(month.abb[lean_lost], collapse = "+"), wording = wording))
}

#' DX2c fare level by calendar quarter vs seasonal ratios (fare-seasonality windows 2010-12 vs 2022-24).
p5_dx2c <- function(fc, fs, unit, start = 2010:2012, end = 2022:2024, small = P5_SMALL_LEVEL) {
  c <- fc[fc$unit == unit & fc$era == "DB1B" & fc$computed %in% TRUE, , drop = FALSE]
  c$year <- as.integer(substr(c$period_q, 1, 4)); c$quarter <- as.integer(substr(c$period_q, 6, 6))
  s <- fs[fs$unit == unit & fs$era == "DB1B", , drop = FALSE]
  q <- bind_rows(lapply(1:4, function(k) {
    ls <- c$median_real[c$quarter == k & c$year %in% start]; le <- c$median_real[c$quarter == k & c$year %in% end]
    rs <- s$seasonal_ratio[s$quarter == k & s$year %in% start]; re <- s$seasonal_ratio[s$quarter == k & s$year %in% end]
    lv_s <- if (length(ls)) median(ls) else NA_real_; lv_e <- if (length(le)) median(le) else NA_real_
    tibble(unit = unit, quarter = k, n_start = length(ls), n_end = length(le), level_start = lv_s, level_end = lv_e,
           level_change = p2_rel_change(lv_s, lv_e)$change,
           ratio_start = if (length(rs)) median(rs) else NA_real_, ratio_end = if (length(re)) median(re) else NA_real_)
  }))
  q$level_band <- p2_band(q$level_change, "level")
  all_lower <- all(!is.na(q$level_change) & q$level_change <= -small)
  list(quarters = q, summary = tibble(unit = unit, quarters_lower_beyond_small = sum(!is.na(q$level_change) & q$level_change <= -small),
       all_quarters_lower = all_lower,
       wording = if (all_lower) "The typical fare was lower in every season, including the busiest; what grew was the gap between seasons."
                 else "Not every season's typical fare was lower beyond the small band (pre-specified wording does not apply)."))
}

# ============================================================================= DX3 · benchmark (§4, [C2])

#' Read T-100 raw annual files and aggregate monthly seats by scope. Service definition = Phase 1 population B:
#' CLASS F, SEATS > 0, summed SEATS. Scopes: national (both endpoints in 50 states + DC; PR and territories
#' excluded), pr_in (mainland -> PR), pr_both (mainland <-> PR).
p5_t100_monthly <- function(files) {
  bind_rows(lapply(files, function(f) {
    d <- read_csv(f, col_select = c(YEAR, MONTH, ORIGIN_STATE_ABR, DEST_STATE_ABR, CLASS, SEATS),
                  col_types = cols(YEAR = "i", MONTH = "i", ORIGIN_STATE_ABR = "c", DEST_STATE_ABR = "c", CLASS = "c", SEATS = "d"), progress = FALSE)
    p5_t100_scope(d)
  })) |> group_by(scope, year, month) |> summarise(seats = sum(seats), .groups = "drop")
}
p5_t100_scope <- function(d) {
  d <- d[d$CLASS %in% "F" & !is.na(d$SEATS) & d$SEATS > 0, , drop = FALSE]
  o <- d$ORIGIN_STATE_ABR; t <- d$DEST_STATE_ABR
  nat <- o %in% P5_MAINLAND & t %in% P5_MAINLAND
  pin <- o %in% P5_MAINLAND & t %in% "PR"
  pout <- o %in% "PR" & t %in% P5_MAINLAND
  agg <- function(k, sel) if (!any(sel)) NULL else tibble(scope = k, year = d$YEAR[sel], month = d$MONTH[sel], seats = d$SEATS[sel])
  bind_rows(agg("national", nat), agg("pr_in", pin), agg("pr_both", pin | pout))
}

#' Window comparison of annual seats and seasonal amplitude per scope (T2a / T3a definitions).
p5_dx3_compare <- function(monthly, start = 2010:2012, end = 2023:2025) {
  yrs <- monthly |> group_by(scope, year) |> summarise(n = n(),
           amplitude = if (n() == 12L) (max(seats) - min(seats)) / (sum(seats) / 12) else NA_real_,   # computed before seats is summarised
           seats = sum(seats), .groups = "drop") |>
    mutate(defined = n == 12L)
  out <- yrs |> group_by(scope) |> summarise(
    seats_start = median(seats[year %in% start & defined]), seats_end = median(seats[year %in% end & defined]),
    amp_start = median(amplitude[year %in% start & defined]), amp_end = median(amplitude[year %in% end & defined]),
    years_ok = sum(defined & year %in% c(start, end)), .groups = "drop") |>
    mutate(seats_change = seats_end / seats_start - 1, amp_change = amp_end / amp_start - 1,
           seats_band = p2_band(seats_change, "level"), amp_band = p2_band(amp_change, "amplitude"))
  list(annual = yrs, windows = out)
}

#' [C2] comparability and classification. `p1_seats`: frozen Phase 1 island-wide T2a window values (start, end)
#' used to confirm that pr_in reproduces the Phase 1 service definition (relative tolerance `tol`).
p5_dx3_classify <- function(w, p1_seats, tol = 0.005, years_needed = 6L) {
  g <- function(s) w[w$scope == s, , drop = FALSE]
  pin <- g("pr_in"); pb <- g("pr_both"); nat <- g("national")
  checks <- tibble(
    check = c("national present, PR excluded by construction", "all window years complete (12 months)", "pr_in reproduces Phase 1 T2a window seats",
              "direction check: pr_in vs pr_both, seats same direction and band", "direction check: pr_in vs pr_both, amplitude same direction and band"),
    pass = c(nrow(nat) == 1,
             all(c(pin$years_ok, pb$years_ok, nat$years_ok) >= years_needed),
             nrow(pin) == 1 && abs(pin$seats_start / p1_seats[["start"]] - 1) <= tol && abs(pin$seats_end / p1_seats[["end"]] - 1) <= tol,
             nrow(pb) == 1 && sign(pin$seats_change) == sign(pb$seats_change) && pin$seats_band == pb$seats_band,
             nrow(pb) == 1 && sign(pin$amp_change) == sign(pb$amp_change) && pin$amp_band == pb$amp_band))
  checks$pass[is.na(checks$pass)] <- FALSE
  if (!all(checks$pass)) return(list(checks = checks, classification = "insufficient", seats_wording = NA_character_, amp_wording = NA_character_))
  # I-DX-6: "about as" iff the relative difference of growth factors, (1 + PR change) / (1 + national change) - 1,
  # lies within the preregistered small band (level 5% for seats; amplitude 10% for seasonal amplitude).
  rel <- function(a, b, kind, up, down, same) { d <- (1 + a) / (1 + b) - 1; if (abs(d) < p2_small(kind)) same else if (d > 0) up else down }
  list(checks = checks, classification = "comparable",
       seats_wording = paste("Scheduled seats to Puerto Rico grew", rel(pin$seats_change, nat$seats_change, "level", "faster than", "slower than", "about as fast as"), "US domestic seats."),
       amp_wording = paste("Puerto Rico's seat calendar changed", rel(pin$amp_change, nat$amp_change, "amplitude", "toward more unevenness than", "toward less unevenness than", "about as much as"), "the US domestic calendar (relative change in seasonal amplitude)."))
}
