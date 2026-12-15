# =============================================================================
# PGH · Phase 1 — analytical foundation: harmonized datasets and measures
# -----------------------------------------------------------------------------
# Implements decisions/2026-12-11_phase1_plan_and_measures.md (§3–§9, §11 Q1–Q13).
# Builds measures only: no trend, comparison or statement answering H0–H4.
# Reuses frozen Phase 0B functions (s9_inputs, screen_rule, rule_cells,
# island_cells, fare_cells, annual_fallback, fixed_basket, concentration,
# T-100 scan) without modifying them. Enforces R1, R2, R4, R8, K3 and Q7 in code.
# P1-1a (amendment 1, decisions/2026-12-11_p1_amendment_1.md): plan §4 row
# metadata (era, source, population) with blocking check P1-A04; empty
# restricted files checked (P1-E06); measure_ids in the manifest (option a);
# F3 disclosure; P1-N01 relabelled (non-interference, not G9). No measure,
# threshold, eligibility rule or population definition changed.
# Requires: provenance.R, cpi.R, acquire_0b.R, s5_checks.R, s6_s7.R,
#           wquantile.R, s9.R, s10.R, tails.R, config_phase0b.R.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })

P1_VERSION <- "P1-1a"
P1_DATA_DIR <- "data/processed"
P1_CHECK_DIR <- "outputs/phase1"
P1_S9C_ARCHIVE <- "decisions/evidence/2026-12-11_s9c"
P1_V1 <- "not evaluated (incomplete quarter; V1)"

# =============================================================================
# Guards (R1, K3, R2, R4, R8)
# =============================================================================
p1_assert_single_era <- function(...) {
  e <- unique(unlist(lapply(list(...), function(d) unique(d$era))))
  if (length(e) > 1) stop("R1/K3: fare data from more than one era cannot be combined or differenced (", paste(e, collapse = ", "), ")", call. = FALSE)
  invisible(TRUE)
}
p1_join_fares <- function(a, b, by) {                       # the only sanctioned fare join (R1)
  p1_assert_single_era(a, b); inner_join(a, b, by = by)
}
P1_MEANMAX <- "(^|_)(mean|avg|average|max|maximum)(_|$)"
p1_assert_no_mean_max <- function(df, name) {
  bad <- grep(P1_MEANMAX, names(df), value = TRUE, ignore.case = TRUE)
  if (length(bad)) stop("R8: mean- or maximum-based column in fare dataset ", name, ": ", paste(bad, collapse = ", "), call. = FALSE)
  invisible(TRUE)
}
p1_incomplete_ok <- function(df, value_cols) {               # R4: incomplete periods never carry values
  inc <- df$fare_status %in% INCOMPLETE_Q
  !any(inc) || all(vapply(value_cols[value_cols %in% names(df)], function(v) all(is.na(df[[v]][inc])), logical(1)))
}

# =============================================================================
# Extended records: airport IDs and coupons, row-for-row identical to s9_inputs()
# =============================================================================
p1_extended_od <- function(read_fun, db1b_prov_file, db1c_prov_file, reg_file, fare_q) {
  bprov <- read_prov(db1b_prov_file)
  per <- q_label(seq(q_parse(DB1B_FIRST_QUARTER), q_parse(DB1B_LAST_QUARTER)))
  files <- vapply(per, function(p) { r <- bprov[bprov$source == "DB1B" & bprov$period == p, , drop = FALSE]; if (nrow(r) == 1) r$local_file else NA_character_ }, "")
  need <- c("OriginAirportID", "DestAirportID", "MktCoupons")
  db1b <- bind_rows(lapply(files[!is.na(files)], function(f) { d <- read_fun(f)
    if (!all(need %in% names(d))) stop("P1: DB1B cache lacks ", paste(setdiff(need, names(d)), collapse = ", "), call. = FALSE)
    d |> transmute(era = "DB1B", period_q = sprintf("%dQ%d", as.integer(Year), as.integer(Quarter)), Origin, Dest, OriginState, DestState,
                   Passengers = as.numeric(Passengers), fare = as.numeric(MktFare), valid_flag = as.numeric(BulkFare) %in% 0,
                   OriginAirportID = as.character(OriginAirportID), DestAirportID = as.character(DestAirportID), MktCoupons = as.integer(MktCoupons)) }))
  msrc <- db1c_month_sources(DB1C_FIRST_MONTH, DB1C_EXPECTED_LATEST, read_prov(db1c_prov_file), read_register(reg_file), verify_raw_zips = FALSE)
  db1c <- bind_rows(lapply(which(msrc$source_ok), function(i) { a <- assign_db1c_reporting_quarter(read_fun(msrc$cache_file[i]), msrc$ym[i])$data
    if (!all(need %in% names(a))) stop("P1: DB1C cache lacks ", paste(setdiff(need, names(a)), collapse = ", "), call. = FALSE)
    a |> transmute(era = "DB1C", period_q, Origin, Dest, OriginState, DestState, Passengers = as.numeric(Passengers), fare = as.numeric(MktAmount),
                   valid_flag = V_Yield %in% "0", OriginAirportID = as.character(OriginAirportID), DestAirportID = as.character(DestAirportID),
                   MktCoupons = as.integer(MktCoupons)) }))
  bind_rows(db1b, db1c) |> filter(period_q %in% fare_q)
}
p1_od_identical <- function(ext, od) {
  cols <- c("era", "period_q", "Origin", "Dest", "Passengers", "fare", "valid_flag")
  nrow(ext) == nrow(od) && all(vapply(cols, function(k) identical(ext[[k]], od[[k]]), logical(1)))
}
# Inbound fare-eligible records = screen_rule() rows with IDs and coupons attached (identity asserted).
p1_kept_ext <- function(ext, qualifying, rule, cpi, scr) {
  s2 <- ext |> filter(OriginState %in% MAINLAND, DestState == "PR", Dest %in% qualifying, !is.na(Passengers), Passengers > 0)
  s3 <- s2 |> filter(valid_flag)
  cq <- unname(cpi$q[s3$period_q])
  keep <- switch(rule, nominal25 = !is.na(s3$fare) & s3$fare >= D4_FLOOR, a1 = !is.na(s3$fare) & s3$fare >= D4_FLOOR * cq / cpi$base, stop("P1: unknown floor rule", call. = FALSE))
  k <- s3[keep, , drop = FALSE]; kp <- scr$kept
  same <- nrow(k) == nrow(kp) && identical(k$era, kp$era) && identical(k$period_q, kp$period_q) && identical(k$Dest, kp$airport) &&
    identical(as.numeric(k$Passengers), as.numeric(kp$Passengers)) && identical(k$fare, kp$fare)
  if (!same) stop("P1: extended screen does not reproduce screen_rule() row for row", call. = FALSE)
  kp |> mutate(Origin = k$Origin, origin_id = k$OriginAirportID, dest_id = k$DestAirportID, MktCoupons = k$MktCoupons, market = paste(k$OriginAirportID, k$DestAirportID, sep = ">"))
}
# Outbound (PR qualifying airport -> mainland), mirror of the §7 screens (Q10). Counts only downstream.
p1_outbound_screen <- function(ext, qualifying, rule, cpi) {
  s2 <- ext |> filter(OriginState == "PR", Origin %in% qualifying, DestState %in% MAINLAND, !is.na(Passengers), Passengers > 0)
  s3 <- s2 |> filter(valid_flag); cq <- unname(cpi$q[s3$period_q])
  keep <- switch(rule, nominal25 = !is.na(s3$fare) & s3$fare >= D4_FLOOR, a1 = !is.na(s3$fare) & s3$fare >= D4_FLOOR * cq / cpi$base)
  list(kept = s3[keep, , drop = FALSE] |> transmute(era, period_q, airport = Origin, Passengers),
       inscope = s2 |> transmute(era, period_q, airport = Origin, Passengers))
}

# =============================================================================
# Fare measures (F1, F2, F3, F5, F6, F7, S2)
# =============================================================================
p1_cell_supported <- function(c) c$fare_status == "supported" & (c$unit == ISLAND | c$in_denominator %in% TRUE)
p1_fare_cells <- function(cells, kept) {
  cells <- cells |> rename(unit = airport)
  out <- lapply(seq_len(nrow(cells)), function(i) {
    c <- cells[i, ]; comp <- p1_cell_supported(c)
    base <- tibble(unit = c$unit, era = c$era, period_q = c$period_q, year = as.integer(substr(c$period_q, 1, 4)), quarter = as.integer(substr(c$period_q, 6, 6)),
                   in_denominator = c$in_denominator, fare_status = c$fare_status, sampled_pax = c$sampled_pax, computed = comp,
                   median_real = NA_real_, p25_real = NA_real_, p75_real = NA_real_, iqr_ratio = NA_real_, nonstop_share = NA_real_,
                   origin_markets = NA_integer_, origin_top1_share = NA_real_, origin_top3_share = NA_real_, origin_hhi = NA_real_,
                   note = if (c$fare_status == INCOMPLETE_Q) P1_V1 else if (!comp) "not computed: cell not supported" else "")
    if (!comp) return(base)
    k <- kept[kept$era == c$era & kept$period_q == c$period_q, , drop = FALSE]; if (c$unit != ISLAND) k <- k[k$airport == c$unit, , drop = FALSE]
    q <- wquantile(k$fare_real, k$Passengers, c(0.25, 0.5, 0.75)); oc <- concentration(k$origin_id, k$Passengers)
    base |> mutate(median_real = q[2], p25_real = q[1], p75_real = q[3], iqr_ratio = q[3] / q[1],
                   nonstop_share = sum(k$Passengers[k$MktCoupons %in% 1L]) / sum(k$Passengers),
                   origin_markets = oc$groups, origin_top1_share = oc$top1_share, origin_top3_share = oc$top3_share, origin_hhi = oc$hhi)
  })
  bind_rows(out)
}
# F3: airports via annual_fallback() (C8, complete era-years only); island-wide with the same rule.
p1_fare_annual <- function(cells_air, cells_isl, eq, kept) {
  fb <- annual_fallback(cells_air, eq) |> transmute(unit = airport, era, year, annual_status, quarters_supported, sampled_pax_year)
  eqy <- eq |> filter(era == "DB1B" | db1c_quarter_class != INCOMPLETE_Q) |> mutate(year = q %/% 4L) |> count(era, year, name = "n_q")
  isl <- cells_isl |> mutate(year = as.integer(substr(period_q, 1, 4))) |> group_by(era, year) |>
    summarise(quarters_supported = sum(fare_status == "supported"), sampled_pax_year = sum(sampled_pax),
              missing = sum(fare_status == "missing source data"), .groups = "drop") |> left_join(eqy, by = c("era", "year")) |>
    mutate(unit = ISLAND, annual_status = case_when(missing > 0 ~ "missing source data", n_q != 4L ~ "partial era-year (not eligible)",
                                                    sampled_pax_year == 0 ~ "no eligible fare observations",
                                                    sampled_pax_year < MIN_PAX_YEAR ~ "insufficient sample", TRUE ~ "supported")) |>
    select(unit, era, year, annual_status, quarters_supported, sampled_pax_year)
  a <- bind_rows(fb, isl)
  a$median_real_year <- vapply(seq_len(nrow(a)), function(i) { if (a$annual_status[i] != "supported") return(NA_real_)
    k <- kept[kept$era == a$era[i] & substr(kept$period_q, 1, 4) == as.character(a$year[i]), , drop = FALSE]
    if (a$unit[i] != ISLAND) k <- k[k$airport == a$unit[i], , drop = FALSE]; wmedian(k$fare_real, k$Passengers) }, numeric(1))
  a
}
# S2: quarter median / annual median, complete era-years with all four quarters supported (Q7, Q9).
p1_fare_seasonality <- function(fc, fa) {
  ok <- fa |> filter(annual_status == "supported")
  fc |> filter(computed) |> inner_join(ok |> select(unit, era, year, median_real_year), by = c("unit", "era", "year")) |>
    group_by(unit, era, year) |> filter(n() == 4L) |> ungroup() |>
    transmute(unit, era, year, quarter, period_q, seasonal_ratio = median_real / median_real_year)
}
# F5: market medians (standalone thresholds, Q6).
p1_market_fares <- function(kept, eq) {
  q <- kept |> group_by(era, period_q, origin_id, dest_id) |>
    summarise(origin = first(Origin), dest = first(airport), records = n(), sampled_pax = sum(Passengers),
              median_real = if (sum(Passengers) >= MIN_PAX_QUARTER) wmedian(fare_real, Passengers) else NA_real_, .groups = "drop") |>
    mutate(status = if_else(sampled_pax >= MIN_PAX_QUARTER, "supported", "below standalone threshold"))
  eqy <- eq |> filter(era == "DB1B" | db1c_quarter_class != INCOMPLETE_Q) |> mutate(year = q %/% 4L) |> count(era, year, name = "n_q")
  y <- kept |> mutate(year = as.integer(substr(period_q, 1, 4))) |> group_by(era, year, origin_id, dest_id) |>
    summarise(origin = first(Origin), dest = first(airport), sampled_pax_year = sum(Passengers), med = wmedian(fare_real, Passengers), .groups = "drop") |>
    left_join(eqy, by = c("era", "year")) |>
    mutate(status = case_when(n_q != 4L ~ "partial era-year (not eligible)", sampled_pax_year < MIN_PAX_YEAR ~ "below standalone threshold", TRUE ~ "supported"),
           median_real_year = if_else(status == "supported", med, NA_real_)) |> select(-med, -n_q)
  list(quarterly = q, annual = y)
}
p1_id_code_consistency <- function(kept) {
  bind_rows(kept |> distinct(id = origin_id, code = Origin) |> mutate(side = "origin"), kept |> distinct(id = dest_id, code = airport) |> mutate(side = "destination")) |>
    group_by(side, id) |> summarise(codes = n_distinct(code), code_list = paste(sort(unique(code)), collapse = "/"), .groups = "drop") |> filter(codes > 1)
}

# =============================================================================
# Fixed basket: links (C1, C2, C3) and chains (Q2–Q7)
# =============================================================================
p1_link <- function(r1, r2) {
  p1_assert_single_era(r1, r2)
  m_all1 <- wmedian(r1$fare_real, r1$Passengers); m_all2 <- wmedian(r2$fare_real, r2$Passengers)
  fb <- fixed_basket(transmute(r1, Origin = market, Passengers, fare_real), transmute(r2, Origin = market, Passengers, fare_real))
  base <- tibble(c1_observed_all = m_all2 / m_all1 - 1, c2_observed_common = NA_real_, c3_reweighted_common = NA_real_,
                 basket_markets = fb$basket_origins, basket_pax_p1 = NA_real_, basket_pax_p2 = NA_real_,
                 excluded_share_p1 = fb$excluded_share_q1, excluded_share_p2 = fb$excluded_share_q2,
                 largest_weight_multiplier = NA_real_, top_market_share = NA_real_, weight_share_err = fb$weight_share_max_err, weight_total_err = fb$weight_total_rel_err)
  if (fb$basket_origins == 0) return(base)
  bk <- intersect(r1$market, r2$market); b1 <- r1[r1$market %in% bk, ]; b2 <- r2[r2$market %in% bk, ]
  s1 <- tapply(b1$Passengers, b1$market, sum); s1 <- s1 / sum(s1); s2 <- tapply(b2$Passengers, b2$market, sum); s2 <- s2 / sum(s2)
  base |> mutate(c2_observed_common = wmedian(b2$fare_real, b2$Passengers) / fb$m1 - 1, c3_reweighted_common = fb$value,
                 basket_pax_p1 = sum(b1$Passengers), basket_pax_p2 = sum(b2$Passengers),
                 largest_weight_multiplier = max(s1[bk] / s2[bk]), top_market_share = max(s1))
}
p1_fixed_basket_links <- function(fc, kept, units) {
  db <- fc |> filter(era == "DB1B"); qs <- sort(unique(q_parse(db$period_q))); kb <- kept[kept$era == "DB1B", , drop = FALSE]
  rows <- list()
  for (u in units) for (q in qs[qs - 4L >= min(qs)]) {
    p1 <- q_label(q - 4L); p2 <- q_label(q)
    c1 <- db[db$unit == u & db$period_q == p1, ]; c2 <- db[db$unit == u & db$period_q == p2, ]
    sup <- nrow(c1) == 1 && nrow(c2) == 1 && isTRUE(c1$computed) && isTRUE(c2$computed)
    rec <- function(p) { k <- kb[kb$period_q == p, , drop = FALSE]; if (u == ISLAND) k else k[k$airport == u, , drop = FALSE] }
    base <- tibble(unit = u, quarter = q %% 4L + 1L, p1, p2, eligible = FALSE, reason = "")
    if (!sup) { rows[[length(rows) + 1]] <- base |> mutate(reason = "a link cell is not supported (no estimate, Q7)"); next }
    l <- p1_link(rec(p1), rec(p2))
    base$eligible <- l$basket_markets > 0 && is.finite(l$c3_reweighted_common); base$reason <- if (base$eligible) "" else "empty basket"
    rows[[length(rows) + 1]] <- bind_cols(base, l)
  }
  bind_rows(rows)
}
# Four quarterly chains per unit; explicit segments; no interpolation (Q3).
p1_chains <- function(fc, links, units) {
  db <- fc |> filter(era == "DB1B"); out <- list()
  for (u in units) for (k in 1:4) {
    cells <- db[db$unit == u & db$quarter == k, ] |> arrange(year); seg <- 0L; active <- FALSE; ref <- NA_integer_; v <- c(NA_real_, NA_real_, NA_real_)
    for (i in seq_len(nrow(cells))) {
      y <- cells$year[i]; st <- "cell not supported (chain break)"
      if (!cells$computed[i]) { active <- FALSE; v <- rep(NA_real_, 3) }
      else {
        l <- links[links$unit == u & links$p2 == cells$period_q[i], ]
        if (active && nrow(l) == 1 && isTRUE(l$eligible)) { v <- v * (1 + c(l$c1_observed_all, l$c2_observed_common, l$c3_reweighted_common)); st <- "linked" }
        else { seg <- seg + 1L; active <- TRUE; ref <- y; v <- c(100, 100, 100); st <- if (seg == 1L) "reference (segment start)" else "new segment after a missing link" }
      }
      out[[length(out) + 1]] <- tibble(unit = u, quarter = k, year = y, period_q = cells$period_q[i], segment = if (active) seg else NA_integer_,
                                       reference_year = if (active) ref else NA_integer_, link_status = st, index_c1 = v[1], index_c2 = v[2], index_c3 = v[3])
    }
  }
  bind_rows(out)
}

# =============================================================================
# Access measures (A1–A7, S1) from T-100 (population B rows)
# =============================================================================
p1_access <- function(inscope_all, qualifying, mstat) {
  inb <- t100_inbound(inscope_all) |> filter(qualifying_row, DEST %in% qualifying) |>
    mutate(sched = suppressWarnings(as.numeric(DEPARTURES_SCHEDULED)))
  months <- mstat$ym
  agg <- function(d) tibble(departures_performed = sum(d$deps, na.rm = TRUE), departures_scheduled = sum(d$sched, na.rm = TRUE),
                            seats = sum(d$seats, na.rm = TRUE), passengers = sum(d$pax, na.rm = TRUE), nonstop_origins = n_distinct(d$ORIGIN),
                            carriers = n_distinct(d$UNIQUE_CARRIER[d$pax > 0]))
  rows <- list()
  for (u in c(qualifying, ISLAND)) {
    du <- if (u == ISLAND) inb else inb[inb$DEST == u, ]
    for (m in months) {
      st <- mstat$status[mstat$ym == m]; d <- du[du$ym == m, ]
      base <- tibble(unit = u, month = ym_lab(m), month_status = if (st != "complete") "incomplete month" else if (!nrow(d)) "no scheduled service" else "service")
      if (st != "complete") { rows[[length(rows) + 1]] <- base; next }
      a <- if (nrow(d)) agg(d) else tibble(departures_performed = 0, departures_scheduled = 0, seats = 0, passengers = 0, nonstop_origins = 0L, carriers = 0L)
      cc <- concentration(d$UNIQUE_CARRIER, d$pax)
      rows[[length(rows) + 1]] <- bind_cols(base, a) |> mutate(load_factor = if (seats > 0) passengers / seats else NA_real_,
        performed_to_scheduled = if (departures_scheduled > 0) departures_performed / departures_scheduled else NA_real_,
        carrier_top1_share = cc$top1_share, carrier_hhi = cc$hhi)
    }
  }
  monthly <- bind_rows(rows) |> relocate(load_factor, performed_to_scheduled, .after = passengers)
  routes <- inb |> mutate(month = ym_lab(ym)) |> group_by(origin = ORIGIN, dest = DEST, month) |>
    summarise(departures_performed = sum(deps, na.rm = TRUE), departures_scheduled = sum(sched, na.rm = TRUE), seats = sum(seats, na.rm = TRUE),
              passengers = sum(pax, na.rm = TRUE), .groups = "drop") |> mutate(load_factor = if_else(seats > 0, passengers / seats, NA_real_))
  cs <- monthly |> filter(month_status != "incomplete month") |> mutate(year = as.integer(substr(month, 1, 4)), mo = as.integer(substr(month, 6, 7))) |>
    group_by(unit, year) |> filter(n() == 12L) |> mutate(seasonal_ratio = if_else(rep(mean(seats) > 0, n()), seats / mean(seats), NA_real_)) |> ungroup() |>
    transmute(unit, year, month = mo, seats, seasonal_ratio)
  list(monthly = monthly, routes = routes, capacity_seasonality = cs)
}
p1_outbound_grid <- function(inscope_all, qualifying, mstat, quarters) {
  ob <- inscope_all |> filter(ORIGIN_STATE_ABR == "PR", DEST_STATE_ABR %in% MAINLAND) |>
    mutate(seats = suppressWarnings(as.numeric(SEATS)), pax = suppressWarnings(as.numeric(PASSENGERS)), deps = suppressWarnings(as.numeric(DEPARTURES_PERFORMED)),
           qualifying_row = CLASS == "F" & seats > 0, DEST = ORIGIN)              # unit = PR origin airport
  t100_service_grid(ob, qualifying, mstat, quarters)
}

# =============================================================================
# Dictionary (G3) and dataset schemas
# =============================================================================
P1_DICTIONARY <- tribble(
  ~measure_id, ~name, ~source, ~population, ~formula, ~denominator, ~granularity, ~period, ~eligibility, ~missing, ~disclosures,
  "F1", "Median real inbound fare", "DB1B; DB1C restricted", "Pop A: fare-eligible survey records (screen_rule)", "wquantile(fare_real, Passengers, 0.5); 2024 dollars, linear CPI", "Fare-eligible sampled passengers in the cell", "Unit x quarter", "DB1B 2010Q1-2025Q2; DB1C restricted", "Cell supported (>= 100; airports in denominator)", "Status kept; never imputed; V1 label", "CPI Oct 2025 (DB1C); floor A1/A2; O1; tails F1-F2",
  "F2", "Fare quartiles and interquartile ratio", "as F1", "as F1", "wquantile at 0.25, 0.75; p75/p25", "as F1", "Unit x quarter", "as F1", "as F1", "as F1", "Quantiles <= p95 only (R8)",
  "F3", "Annual median real fare", "as F1", "as F1", "wquantile over the unit-year", "Sampled passengers in the year", "Unit x year", "Complete era-years only", "C8: >= 400 and complete era-year, no missing source", "Partial era-years listed, not computed", "Annual values from complete era-years with fewer than four supported quarters reflect served quarters only (incl. BQN 2020 fallback, K4); cases listed in each build report",
  "F4", "Chained matched-market fare index (C1, C2, C3)", "DB1B", "Pop A; market = origin ID x destination ID", "C1 observed all; C2 observed common markets; C3 reweighted common markets (fixed_basket); chained by quarter", "Basket passengers per period", "Unit x same-quarter year-over-year link; four quarterly chains", "DB1B 2010Q1-2025Q2", "Both link cells supported; basket non-empty", "Missing link breaks the chain; new explicit segment; no interpolation", "Basket fixed within links only; diagnostics; island-wide fixes origin and destination",
  "F5", "Market median real fare", "DB1B; DB1C restricted", "Pop A", "wquantile within market", "Sampled passengers in the market-period", "Market x quarter; market x year", "as F1", "Standalone: >= 100 per quarter, >= 400 per complete era-year (Q6)", "Below threshold: listed, not computed", "Thinner than airport cells",
  "F6", "Nonstop share of fare-eligible passengers", "as F1", "as F1", "Passengers with MktCoupons == 1 / all", "Fare-eligible sampled passengers", "Unit x quarter", "as F1", "Cell supported", "as F1", "Survey nonstop markets are not T-100 nonstop routes",
  "F7", "Origin concentration (fare-eligible)", "as F1", "as F1", "Top-1, top-3 share, HHI (0-1) over origin airport IDs", "Fare-eligible passengers with an origin", "Unit x quarter", "as F1", "Cell supported", "Missing origin excluded", "Island-wide: origin concentration, not route concentration",
  "S2", "Fare seasonality", "DB1B", "as F1", "Quarter median / annual median of the same unit-year", "Annual median (F3)", "Unit x quarter", "Complete era-years with four supported quarters", "F3 supported and all four quarters supported", "Year skipped", "Quarterly only; O1",
  "A1", "Departures performed", "T-100", "Pop B: T-100 class F, seats > 0, mainland -> qualifying PR airport", "Sum DEPARTURES_PERFORMED", "None (count)", "Unit x month; route x month", "2010-01 to 2026-09", "Month complete", "No service: zero, labelled; incomplete month: no value", "D1 source completeness; AM1",
  "A1s", "Departures scheduled", "T-100", "as A1", "Sum DEPARTURES_SCHEDULED", "None (count)", "as A1", "as A1", "as A1", "as A1", "Scheduled is not performed",
  "A2", "Seats", "T-100", "as A1", "Sum SEATS", "None (count)", "as A1", "as A1", "as A1", "as A1", "as A1",
  "A3", "Passengers transported (nonstop segments)", "T-100", "as A1", "Sum PASSENGERS", "None (count)", "as A1", "as A1", "as A1", "as A1", "Segment passengers, not O&D journeys; cross-era volumes from T-100 only (R5)",
  "A4", "Load factor", "T-100", "as A1", "Passengers / seats", "Seats (> 0)", "as A1", "as A1", "Seats > 0", "Undefined: no value", "T-100 only",
  "A5", "Performed-to-scheduled ratio", "T-100", "as A1", "Departures performed / departures scheduled", "Departures scheduled (> 0)", "Unit x month", "as A1", "Scheduled > 0", "Undefined: no value", "Operations, not demand",
  "A6", "Nonstop origins served", "T-100", "as A1", "Count of mainland origins with qualifying service", "None (count)", "Unit x month", "as A1", "Month complete", "as A1", "",
  "A7", "Carrier count and concentration", "T-100", "Pop B: T-100 inbound nonstop passengers", "Count of carriers with passengers; top-1 share; HHI (0-1) over UNIQUE_CARRIER", "Transported passengers", "Unit x month", "as A1", "Service with passengers", "No service: count 0, shares empty", "No individual airline results; codes not mapped (C10)",
  "S1", "Capacity seasonality", "T-100", "as A1", "Seats in month / mean monthly seats of the unit-year", "Mean monthly seats of the unit-year", "Unit x month", "Calendar years with 12 complete months", "12 complete months", "Year skipped", "Not a fare statistic",
  "O1", "Outbound readiness (sensitivity)", "DB1B; DB1C", "Pop O: PR qualifying airport -> mainland, mirrored screens; expected cells from the outbound T-100 grid", "Cell statuses and counts under the same thresholds", "Outbound T-100 service (expected cells)", "Unit x quarter", "Both eras (counts only)", "As F1 statuses", "Status kept", "Readiness only; comparison deferred to Phase 2")
P1_SCHEMA <- list(
  p1_fare_cells = list(keys = c("unit", "era", "period_q"), status = c("year", "quarter", "in_denominator", "fare_status", "sampled_pax", "computed", "note"),
                       measures = c(median_real = "F1", p25_real = "F2", p75_real = "F2", iqr_ratio = "F2", nonstop_share = "F6", origin_markets = "F7", origin_top1_share = "F7", origin_top3_share = "F7", origin_hhi = "F7")),
  p1_fare_annual = list(keys = c("unit", "era", "year"), status = c("annual_status", "quarters_supported", "sampled_pax_year"), measures = c(median_real_year = "F3")),
  p1_fare_seasonality = list(keys = c("unit", "era", "year", "quarter"), status = c("period_q"), measures = c(seasonal_ratio = "S2")),
  p1_market_fares = list(keys = c("era", "period_q", "origin_id", "dest_id"), status = c("origin", "dest", "records", "sampled_pax", "status"), measures = c(median_real = "F5")),
  p1_market_fares_annual = list(keys = c("era", "year", "origin_id", "dest_id"), status = c("origin", "dest", "sampled_pax_year", "status"), measures = c(median_real_year = "F5")),
  p1_fixed_basket_links = list(keys = c("unit", "quarter", "p1", "p2"), status = c("eligible", "reason"),
                               measures = c(c1_observed_all = "F4", c2_observed_common = "F4", c3_reweighted_common = "F4", basket_markets = "F4", basket_pax_p1 = "F4", basket_pax_p2 = "F4",
                                            excluded_share_p1 = "F4", excluded_share_p2 = "F4", largest_weight_multiplier = "F4", top_market_share = "F4", weight_share_err = "F4", weight_total_err = "F4")),
  p1_fixed_basket_chains = list(keys = c("unit", "quarter", "year"), status = c("period_q", "segment", "reference_year", "link_status"), measures = c(index_c1 = "F4", index_c2 = "F4", index_c3 = "F4")),
  p1_access_monthly = list(keys = c("unit", "month"), status = c("month_status"),
                           measures = c(departures_performed = "A1", departures_scheduled = "A1s", seats = "A2", passengers = "A3", load_factor = "A4", performed_to_scheduled = "A5",
                                        nonstop_origins = "A6", carriers = "A7", carrier_top1_share = "A7", carrier_hhi = "A7")),
  p1_access_routes_monthly = list(keys = c("origin", "dest", "month"), status = character(), measures = c(departures_performed = "A1", departures_scheduled = "A1s", seats = "A2", passengers = "A3", load_factor = "A4")),
  p1_capacity_seasonality = list(keys = c("unit", "year", "month"), status = c("seats"), measures = c(seasonal_ratio = "S1")),
  p1_outbound_readiness = list(keys = c("unit", "era", "period_q"), status = c("expected", "in_denominator", "fare_status", "records", "sampled_pax", "outbound_records_retained"), measures = c(), ids = "O1"))
P1_FARE_DATASETS <- c("p1_fare_cells", "p1_fare_annual", "p1_fare_seasonality", "p1_market_fares", "p1_market_fares_annual", "p1_fixed_basket_links", "p1_fixed_basket_chains")
# Plan §4 row metadata (amendment 1). source: "era" = copy the row's era; otherwise a constant.
# era_const: era added to a fare dataset that has none (DB1B-only by construction, K3).
P1_POP <- c(A = "Pop A", B = "Pop B", O = "Pop O")   # defined in the dictionary population column
P1_META <- list(
  p1_fare_cells = list(source = "era", population = "A"), p1_fare_annual = list(source = "era", population = "A"),
  p1_fare_seasonality = list(source = "era", population = "A"), p1_market_fares = list(source = "era", population = "A"),
  p1_market_fares_annual = list(source = "era", population = "A"),
  p1_fixed_basket_links = list(era_const = "DB1B", source = "era", population = "A"), p1_fixed_basket_chains = list(era_const = "DB1B", source = "era", population = "A"),
  p1_access_monthly = list(source = "T-100", population = "B"), p1_access_routes_monthly = list(source = "T-100", population = "B"),
  p1_capacity_seasonality = list(source = "T-100", population = "B"), p1_outbound_readiness = list(source = "era", population = "O"))
p1_meta_cols <- function(name) { m <- P1_META[[name]]; c(if (!is.null(m$era_const)) "era", "source", "population") }
p1_measure_ids <- function(name) { s <- P1_SCHEMA[[name]]; ids <- if (!is.null(s$ids)) s$ids else unique(unname(s$measures)); paste(ids, collapse = ";") }
p1_add_meta <- function(df, name) {
  m <- P1_META[[name]]; if (is.null(m)) stop("No plan §4 metadata defined for ", name, call. = FALSE)
  if (!is.null(m$era_const)) { if ("era" %in% names(df)) stop(name, " already has an era column", call. = FALSE); df$era <- rep(m$era_const, nrow(df)) }
  if (any(c("source", "population") %in% names(df))) stop(name, " already has source or population", call. = FALSE)
  df$source <- if (identical(m$source, "era")) df$era else rep(m$source, nrow(df)); df$population <- rep(unname(P1_POP[m$population]), nrow(df))
  keys <- P1_SCHEMA[[name]]$keys
  relocate(df, any_of(setdiff(p1_meta_cols(name), keys)), .after = all_of(keys[length(keys)]))
}
P1_ERAS <- c("DB1B", "DB1C")
p1_meta_ok <- function(name, df) {
  m <- P1_META[[name]]; why <- character()
  blank <- function(x) is.na(x) | !nzchar(as.character(x))
  for (k in c("source", "population")) if (!k %in% names(df)) why <- c(why, paste("missing", k)) else if (any(blank(df[[k]]))) why <- c(why, paste("blank", k))
  needs_era <- name %in% P1_FARE_DATASETS || identical(m$source, "era")
  if (needs_era && !"era" %in% names(df)) why <- c(why, "missing era")
  if (needs_era && "era" %in% names(df) && !all(df$era %in% P1_ERAS)) why <- c(why, "era outside DB1B/DB1C")
  if (!is.null(m$era_const) && "era" %in% names(df) && !all(df$era == m$era_const)) why <- c(why, paste("era not", m$era_const))
  if (!length(why)) {
    if (identical(m$source, "era") && !all(df$source == df$era)) why <- c(why, "source differs from era")
    if (!identical(m$source, "era") && !all(df$source == m$source)) why <- c(why, paste("source not", m$source))
    if (!all(df$population == P1_POP[[m$population]])) why <- c(why, paste("population not", P1_POP[[m$population]]))
  }
  list(ok = !length(why), why = paste(why, collapse = "; "))
}
# Restricted files (R2, amendment 1): same columns as the eligible counterpart; DB1C rows only; refused by the
# release filter; datasets that are DB1B-only by construction (era_const) leave their restricted file empty.
p1_restricted_ok <- function(written) {
  rf <- written[grepl("_db1c_restricted\\.csv$", written)]; why <- character()
  for (f in rf) {
    n <- sub("_db1c_restricted\\.csv$", "", path_file(f)); e <- path(path_dir(f), paste0(n, ".csv"))
    d <- read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE)
    if (!file_exists(e) || !identical(names(d), names(read_csv(e, n_max = 0, col_types = cols(.default = "c"), show_col_types = FALSE)))) why <- c(why, paste(n, "columns differ from eligible file"))
    if (nrow(d) && !all(d$era == "DB1C")) why <- c(why, paste(n, "holds a non-DB1C row"))
    if (!is.null(P1_META[[n]]$era_const) && nrow(d) != 0) why <- c(why, paste(n, "should be empty"))
  }
  if (any(p1_release_filter(rf)$allowed)) why <- c(why, "release filter allows a restricted file")
  list(ok = !length(why), n = length(rf), n_empty = sum(vapply(rf, function(f) nrow(read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE)) == 0, logical(1))), why = paste(why, collapse = "; "))
}
p1_schema_ok <- function(name, df) {
  s <- P1_SCHEMA[[name]]; cols <- unique(c(s$keys, p1_meta_cols(name), s$status, names(s$measures)))
  ok_cols <- setequal(names(df), cols); ok_dict <- all(unique(unname(s$measures)) %in% P1_DICTIONARY$measure_id)
  list(ok = ok_cols && ok_dict, why = if (!ok_cols) paste("columns differ:", paste(setdiff(union(names(df), cols), intersect(names(df), cols)), collapse = ", ")) else if (!ok_dict) "measure missing from dictionary" else "")
}
P1_DICT_REQUIRED <- c("name", "source", "population", "formula", "denominator", "granularity", "period", "eligibility", "missing")
p1_dictionary_complete <- function(d = P1_DICTIONARY) all(vapply(P1_DICT_REQUIRED, function(k) all(nzchar(d[[k]])), logical(1)))

# =============================================================================
# Writing with R2 split and R8 guard
# =============================================================================
p1_write <- function(df, name, dir) {
  if (name %in% P1_FARE_DATASETS) p1_assert_no_mean_max(df, name)
  if ("era" %in% names(df) && name %in% P1_FARE_DATASETS) {
    f1 <- path(dir, paste0(name, ".csv")); f2 <- path(dir, paste0(name, "_db1c_restricted.csv"))
    write_csv(df[df$era == "DB1B", , drop = FALSE], f1, na = ""); write_csv(df[df$era != "DB1B", , drop = FALSE], f2, na = "")
    c(f1, f2)
  } else { f <- path(dir, paste0(name, ".csv")); write_csv(df, f, na = ""); f }
}
p1_classification <- function(file) if (grepl("_db1c_restricted\\.csv$", file)) "RESTRICTED: DB1C provisional fares (V_Yield unresolved; R2)" else "eligible after review (Phase 5 disclosure review before publication)"
p1_release_filter <- function(files) tibble(file = files, classification = vapply(files, p1_classification, ""), allowed = !grepl("_db1c_restricted\\.csv$", files))

# =============================================================================
# Runner
# =============================================================================
p1_frozen <- function(dirs = c("decisions", "outputs/phase0b"), code = path("R/functions", c("s9.R", "s10.R", "s11.R", "tails.R"))) {
  f <- c(unlist(lapply(dirs[dir_exists(dirs)], function(d) dir_ls(d, recurse = TRUE, type = "file"))), code); f <- f[file_exists(f)]
  setNames(vapply(f, prov_md5, ""), f)
}
run_p1_build <- function(data_dir = P1_DATA_DIR, check_dir = P1_CHECK_DIR, out0b = "outputs/phase0b", read_fun = read_cache, t100_dir = "data/raw/t100",
                         reg_file = REGISTER_FILE, db1b_prov_file = DB1B_PROV_FILE, db1c_prov_file = DB1C_PROV_FILE, verify_raw_zips = FALSE,
                         approvals_file = APPROVALS_FILE, s9c_archive = P1_S9C_ARCHIVE, .test_hook = NULL) {
  dir_create(c(data_dir, check_dir))
  for (d in c(data_dir, check_dir)) { o <- dir_ls(d, regexp = "/p1_[^/]*$"); if (length(o)) { file_delete(o[!dir_exists(o)]); if (any(dir_exists(o))) dir_delete(o[dir_exists(o)]) } }
  t0 <- Sys.time(); h0 <- p1_frozen(); ck <- list(); written <- character()
  add <- function(x) ck[[length(ck) + 1]] <<- x
  blocked <- function() any(vapply(ck, function(x) isTRUE(x$blocking) && x$status == "FAIL", logical(1)))
  fin <- function(...) p1_finish(data_dir, check_dir, ck, written, t0, h0, verify_raw_zips, ...)
  a7 <- valid_approval("d7", out0b, approvals_file); a4 <- valid_approval("d4", out0b, approvals_file)
  bd <- path(out0b, "s9b_decision.csv")
  chain <- !is.null(a7) && !is.null(a4) && file_exists(bd) && identical(read_csv(bd, col_types = cols(.default = "c"), show_col_types = FALSE)$d7_approval_id, a7$approval_id)
  add(chk("P1-G01", "G1", "Valid S9 approvals 1 (CPI) and 2 (floor)", TRUE, chain, if (chain) glue("CPI {a7$decision}; floor {a4$decision}") else "missing or invalid approvals"))
  if (!chain) return(fin())
  inp <- s9_inputs(read_fun, t100_dir, reg_file, db1b_prov_file, db1c_prov_file, verify_raw_zips, function(x) { x$id <- sub("^S9-", "P1-", x$id); add(x) }, function(id, d) NULL)
  if (blocked()) return(fin())
  cpi <- cpi_lookup(inp$cm, a7$decision); rule <- a4$decision; qual <- inp$disc$qualifying; units <- c(qual, ISLAND)
  fare_q <- unique(inp$od$period_q)
  ext <- tryCatch(p1_extended_od(read_fun, db1b_prov_file, db1c_prov_file, reg_file, fare_q), error = function(e) e)
  idok <- !inherits(ext, "error") && p1_od_identical(ext, inp$od)
  add(chk("P1-I10", "Q13", "Extended records (airport IDs, coupons) row-for-row identical to the frozen loader", TRUE, idok, if (idok) glue("{nrow(ext)} records") else "differs or columns missing"))
  if (!idok) return(fin())
  scr <- screen_rule(inp$od, qual, rule, cpi)
  kept <- tryCatch(p1_kept_ext(ext, qual, rule, cpi, scr), error = function(e) NULL)
  if (!is.null(.test_hook) && !is.null(kept)) kept <- .test_hook(kept)
  add(chk("P1-I11", "Q13", "Inbound fare-eligible records identical to screen_rule() with IDs attached", TRUE, !is.null(kept), if (is.null(kept)) "differs" else glue("{nrow(kept)} records")))
  if (is.null(kept)) return(fin())
  cells_air <- rule_cells(scr, inp$grid, inp$eq, inp$src, RULES[[rule]]); cells_isl <- island_cells(scr, inp$eq, inp$src)
  # ---- anchors (G2)
  s9c <- read_csv(path(s9c_archive, "s9c_coverage_cells.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)
  cmp <- full_join(cells_air |> transmute(airport, era, period_q, a = fare_status, b = as.character(in_denominator), p = sampled_pax),
                   s9c |> transmute(airport, era, period_q, a0 = fare_status, b0 = in_denominator, p0 = as.numeric(sampled_pax)), by = c("airport", "era", "period_q")) |>
    mutate(same = coalesce(a == a0 & toupper(b) == toupper(b0) & (a0 %in% INCOMPLETE_Q | p == p0), FALSE))
  add(chk("P1-A01", "G2", "Fare-cell statuses, denominator flags and sampled passengers reproduce archived S9 stage C", TRUE, all(cmp$same), glue("{sum(cmp$same)}/{nrow(cmp)} cells")))
  cells <- bind_rows(select(cells_air, airport, era, period_q, in_denominator, fare_status, sampled_pax), select(cells_isl, airport, era, period_q, in_denominator, fare_status, sampled_pax))
  fc <- p1_fare_cells(cells, kept)
  s9b <- read_csv(path(out0b, "s9b_cells.csv"), show_col_types = FALSE)          # base = nominal25; alternative rows carry their rule
  s9b <- if (rule == "nominal25") s9b |> filter(status_base == "supported") |> distinct(airport, era, period_q, med_base) else
    s9b |> filter(rule == !!rule, status_alt == "supported") |> distinct(airport, era, period_q, med_base = med_alt)
  an <- fc |> filter(computed, unit != ISLAND) |> inner_join(s9b, by = c(unit = "airport", "era", "period_q"))
  a2 <- nrow(an) == sum(fc$computed & fc$unit != ISLAND) && nrow(an) > 0 && all(abs(an$median_real - an$med_base) <= 1e-9 * pmax(1, abs(an$med_base)))
  add(chk("P1-A02", "G2", "F1 equals the approved S9 stage B median (approved floor rule) for every supported airport cell", TRUE, a2, glue("{nrow(an)} cells compared")))
  if (blocked()) return(fin())
  # ---- measures
  fa <- p1_fare_annual(cells_air, cells_isl, inp$eq, kept); fs <- p1_fare_seasonality(fc, fa); mk <- p1_market_fares(kept, inp$eq)
  links <- p1_fixed_basket_links(fc, kept, units); chains <- p1_chains(fc, links, units)
  t100_files <- dir_ls(t100_dir, regexp = "/T100_[0-9]{4}\\.csv$", recurse = FALSE); scans <- lapply(t100_files, scan_t100_file)
  mstat <- t100_month_status(bind_rows(lapply(scans, `[[`, "month_rows")), ym_parse(T100_FIRST_MONTH), ym_parse(T100_EXPECTED_LATEST))
  insc <- bind_rows(lapply(scans, `[[`, "inscope")); rm(scans)
  ac <- p1_access(insc, qual, mstat)
  og <- p1_outbound_grid(insc, qual, mstat, sort(unique(inp$eq$q))); osc <- p1_outbound_screen(ext, qual, rule, cpi)
  ret <- ext |> filter(OriginState == "PR") |> count(era, period_q, name = "outbound_records_retained")
  ob <- fare_cells(og, inp$eq, osc, inp$src, "outbound sensitivity (mirrored screens)") |>
    transmute(unit = airport, era, period_q, expected, in_denominator, fare_status, records, sampled_pax) |>
    left_join(ret, by = c("era", "period_q")) |> mutate(outbound_records_retained = coalesce(outbound_records_retained, 0L))
  idc <- p1_id_code_consistency(kept)
  # ---- enforcement checks (G6, G7)
  e1 <- nrow(links) > 0 && all(links$p1 < "2025Q3" & links$p2 < "2025Q3")
  inc_ok <- p1_incomplete_ok(fc, c("median_real", "p25_real", "p75_real", "iqr_ratio", "nonstop_share", "origin_hhi"))
  q7 <- { el <- links[links$eligible, ]; sup <- fc |> filter(era == "DB1B", computed) |> transmute(k = paste(unit, period_q))
          all(paste(el$unit, el$p1) %in% sup$k & paste(el$unit, el$p2) %in% sup$k) && all(is.na(chains$index_c3[chains$link_status == "cell not supported (chain break)"])) }
  wc <- links |> filter(eligible); wc_ok <- all(wc$weight_share_err <= 1e-9 & wc$weight_total_err <= 1e-9)
  add(chk("P1-E01", "R1 / K3", "No fixed-basket link or chain crosses the 2025 break (DB1B links only)", TRUE, e1, glue("{nrow(links)} links")))
  add(chk("P1-E03", "R4", "Incomplete quarters carry no fare value", TRUE, inc_ok, glue("{sum(fc$fare_status == INCOMPLETE_Q)} incomplete cells")))
  add(chk("P1-E05", "Q7", "Links and chains use only supported cells; unsupported cells produce no link, chain value or seasonality value", TRUE, q7, glue("{sum(links$eligible)} eligible links; {nrow(fs)} seasonality rows")))
  add(chk("P1-B01", "F4", "Basket weights reproduce reference shares and conserve totals in every eligible link", TRUE, length(wc_ok) && wc_ok, glue("{nrow(wc)} links")))
  add(chk("P1-M01", "G5", "Airport ID-code consistency (listed, never mapped by inference)", FALSE, NA, glue("{nrow(idc)} IDs with more than one code")))
  add(chk("P1-O01", "G10 / Q10", "Outbound readiness on its own T-100 grid (counts only)", FALSE, NA,
          glue("{sum(ob$in_denominator %in% TRUE)} expected outbound cells; {sum(ob$in_denominator %in% TRUE & ob$fare_status == 'supported')} supported; outbound records retained in {sum(ret$outbound_records_retained > 0)}/{length(fare_q)} fare periods")))
  if (blocked()) return(fin())
  ds <- list(p1_fare_cells = fc, p1_fare_annual = fa, p1_fare_seasonality = fs, p1_market_fares = mk$quarterly, p1_market_fares_annual = mk$annual,
             p1_fixed_basket_links = links, p1_fixed_basket_chains = chains, p1_access_monthly = ac$monthly, p1_access_routes_monthly = ac$routes,
             p1_capacity_seasonality = ac$capacity_seasonality, p1_outbound_readiness = ob)
  ds <- setNames(lapply(names(ds), function(n) p1_add_meta(ds[[n]], n)), names(ds))   # plan §4 metadata (amendment 1)
  sc <- lapply(names(ds), function(n) p1_schema_ok(n, ds[[n]])); names(sc) <- names(ds)
  dict_ok <- all(vapply(sc, `[[`, logical(1), "ok")) && p1_dictionary_complete()
  add(chk("P1-A03", "G3", "Every dataset column is a key, a status field or a dictionary measure; dictionary entries complete", TRUE, dict_ok,
          if (dict_ok) glue("{length(ds)} datasets; {nrow(P1_DICTIONARY)} measures") else paste(names(sc)[!vapply(sc, `[[`, logical(1), "ok")], collapse = ", ")))
  mo <- lapply(names(ds), function(n) p1_meta_ok(n, ds[[n]])); names(mo) <- names(ds); meta_ok <- all(vapply(mo, `[[`, logical(1), "ok"))
  add(chk("P1-A04", "Plan §4 (amendment 1)", "Every dataset carries source and population on every row; every fare dataset carries era (DB1B/DB1C); source = era for survey rows, T-100 for access rows", TRUE, meta_ok,
          if (meta_ok) glue("{length(ds)} datasets") else paste(glue("{names(mo)[!vapply(mo, `[[`, logical(1), 'ok')]}: {vapply(mo[!vapply(mo, `[[`, logical(1), 'ok')], `[[`, '', 'why')}"), collapse = " | ")))
  r8 <- tryCatch({ for (n in P1_FARE_DATASETS) p1_assert_no_mean_max(ds[[n]], n); TRUE }, error = function(e) FALSE)
  add(chk("P1-E04", "R8", "No mean- or maximum-based column in any fare dataset", TRUE, r8, glue("{length(P1_FARE_DATASETS)} fare datasets")))
  if (blocked()) return(fin())
  for (n in names(ds)) written <- c(written, p1_write(ds[[n]], n, data_dir))
  elig_fare <- written[!grepl("_db1c_restricted", written) & sub("\\.csv$", "", path_file(written)) %in% P1_FARE_DATASETS]
  r2 <- length(elig_fare) > 0 && all(vapply(elig_fare, function(f) { d <- read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE); !("era" %in% names(d)) || all(d$era != "DB1C") }, logical(1)))
  add(chk("P1-E02", "R2", "DB1C fare rows only in RESTRICTED files; release filter refuses them", TRUE, r2 && !any(p1_release_filter(written)$allowed[grepl("restricted", written)]), glue("{sum(grepl('restricted', written))} restricted files")))
  rk <- p1_restricted_ok(written)
  add(chk("P1-E06", "R2 (amendment 1)", "Restricted files have their eligible file's columns, DB1C rows only and are refused by the release filter; DB1B-only datasets leave theirs empty", TRUE, rk$ok,
          if (rk$ok) glue("{rk$n} restricted files; {rk$n_empty} empty") else rk$why))
  man <- tibble(file = as.character(written), dataset = sub("(_db1c_restricted)?\\.csv$", "", path_file(written)), classification = vapply(written, p1_classification, ""),
                rows = vapply(written, function(f) nrow(read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE)), integer(1)),
                columns = vapply(written, function(f) paste(names(read_csv(f, n_max = 0, show_col_types = FALSE)), collapse = ";"), ""),
                keys = vapply(sub("(_db1c_restricted)?\\.csv$", "", path_file(written)), function(n) paste(P1_SCHEMA[[n]]$keys, collapse = ";"), ""),
                measure_ids = vapply(sub("(_db1c_restricted)?\\.csv$", "", path_file(written)), p1_measure_ids, ""),
                md5 = vapply(written, prov_md5, ""), implementation = P1_VERSION,
                src_approval_d7 = a7$results_fingerprint, src_approval_d4 = a4$results_fingerprint, src_register_md5 = prov_md5(reg_file),
                src_s9c_cells_md5 = prov_md5(path(s9c_archive, "s9c_coverage_cells.csv")))
  write_csv(man, path(check_dir, "p1_manifest.csv")); write_csv(P1_DICTIONARY, path(check_dir, "p1_measure_dictionary.csv"))
  if (nrow(idc)) write_csv(idc, path(check_dir, "p1_id_code_consistency.csv"))
  fin(ds = ds)
}
# F3 disclosure (amendment 1): annual values from complete era-years with fewer than four supported quarters
p1_f3_disclosure <- function(fa) {
  x <- fa[fa$annual_status == "supported" & fa$quarters_supported < 4L, , drop = FALSE] |> arrange(era, unit, year)
  c("## F3 disclosure: annual values from fewer than four supported quarters", "",
    "These values reflect served quarters only (BQN 2020 is the K4 fallback).", "",
    if (nrow(x)) glue("- {x$unit} {x$era} {x$year}: {x$quarters_supported} supported quarter(s)") else "- none", "")
}
p1_finish <- function(data_dir, check_dir, ck, written, t0, h0, verify_raw_zips, ds = NULL) {
  h1 <- p1_frozen(); same <- identical(h0, h1)
  ck[[length(ck) + 1]] <- chk("P1-N01", "Non-interference (review point 8)", "Frozen Phase 0B code, decisions and outputs byte-identical; only p1_* written", TRUE, same, glue("{length(h1)} files compared"))
  res <- bind_rows(ck); bf <- filter(res, blocking, status == "FAIL")
  verdict <- if (nrow(bf)) "BLOCKED — blocking checks not passed (fail-closed: no datasets)" else "COMPLETED — all blocking checks passed"
  if (nrow(bf)) for (f in written) if (file_exists(f)) file_delete(f)
  write_csv(res, path(check_dir, "p1_checks.csv"))
  rep <- c("# PGH · Phase 1 — analytical foundation build", "",
           glue("Generated {format(Sys.time(), '%Y-%m-%d %H:%M %Z')} by R/11_phase1_build.R ({P1_VERSION}; {round(as.numeric(difftime(Sys.time(), t0, units = 'secs')))} s; raw zips re-hashed: {verify_raw_zips})."),
           "Definitions: `decisions/2026-12-11_phase1_plan_and_measures.md` (§3–§9, Q1–Q13). Measures only: no H0–H4 statement. DB1C fares RESTRICTED (R2); no cross-era fare series (R1, K3).", "",
           if (!is.null(ds)) c("## Datasets (rows)", "", glue("- {names(ds)}: {vapply(ds, nrow, integer(1))}"), ""),
           if (!is.null(ds)) p1_f3_disclosure(ds$p1_fare_annual),
           glue("## Run verdict: {verdict}"), "", "| ID | Decision | Check | Blocking | Status | Detail |", "|---|---|---|---|---|---|",
           glue("| {res$id} | {res$decision} | {res$check} | {ifelse(res$blocking, 'yes', 'no')} | {res$status} | {gsub('\\\\|', '/', res$detail)} |"))
  writeLines(rep, path(check_dir, "p1_report.md"))
  console <- c(capture.output(print(as.data.frame(res[, c("id", "status", "check")]), right = FALSE)), "", verdict)
  if (!nrow(bf) && !is.null(ds)) {
    tok <- leak_tokens(c(ds$p1_fare_cells$iqr_ratio, ds$p1_fixed_basket_links$c3_reweighted_common, ds$p1_fixed_basket_links$c1_observed_all),
                       c(ds$p1_fare_cells$median_real, ds$p1_fare_cells$p25_real, ds$p1_fare_cells$p75_real, ds$p1_market_fares$median_real))
    hits <- sum(leak_scan_files(path(check_dir, c("p1_checks.csv", "p1_report.md", "p1_manifest.csv")), tok)$hits) + length(leak_scan_text(console, tok))
    if (hits > 0) { for (f in written) if (file_exists(f)) file_delete(f); v <- "BLOCKED — fare value found in checks, report, manifest or console"
      writeLines(c("# PGH · Phase 1 build — BLOCKED", "", v), path(check_dir, "p1_report.md")); return(list(checks = res, blocking_fail = TRUE, verdict = v, console = v)) }
  }
  list(checks = res, blocking_fail = nrow(bf) > 0, verdict = verdict, console = console, written = written)
}
