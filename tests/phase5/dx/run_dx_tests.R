# =============================================================================
# PGH · Phase 5 DX tests (offline, synthetic data only)
# Run from the project root:   Rscript tests/phase5/dx/run_dx_tests.R
# Known-answer tests for every DX function in R/functions/p5_dx.R, including the
# pre-specified classification and wording rules (addendum §2-§4, [C1], [C2]).
# No real data is read; writes only tests/phase5/dx/last_dx_results.csv.
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
sys.source(path(ROOT, "R/functions/p2_tests.R"), envir = globalenv())
sys.source(path(ROOT, "R/functions/wquantile.R"), envir = globalenv())
sys.source(Sys.getenv("PGH_DX_SRC", path(ROOT, "R/functions/p5_dx.R")), envir = globalenv())
results <- list()
check <- function(id, scenario, ok, detail = "") {
  ok <- tryCatch(isTRUE(ok), error = function(e) { detail <<- paste("error:", conditionMessage(e)); FALSE })
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (ok) "PASS" else "FAIL", detail = paste(as.character(detail), collapse = " "))
}
near <- function(a, b, tol = 1e-10) isTRUE(length(a) == length(b) && all(abs(a - b) < tol))
errs <- function(expr) inherits(tryCatch(expr, error = function(e) e), "error")

# ---------------------------------------------------------------- synthetic market fares
qs_start <- q_seq("2010Q1", "2012Q4"); qs_end <- q_seq("2022Q3", "2025Q2")
mk <- function(origin, dest, qs, fare, pax = 100, status = "supported")
  tibble(era = "DB1B", period_q = qs, origin_id = origin, dest_id = dest, source = "DB1B", population = "Pop A",
         origin = origin, dest = dest, records = pax, sampled_pax = pax, median_real = ifelse(status == "supported", fare, NA_real_), status = status)
end_noQ4 <- qs_end[!endsWith(qs_end, "Q4")]                                   # 9 quarters, no calendar Q4
mf <- bind_rows(
  mk("AAA", "SJU", qs_start, 200, 100), mk("AAA", "SJU", qs_end, 150, 120),     # A: all quarters, -25%
  mk("BBB", "SJU", qs_start, 100, 50),  mk("BBB", "SJU", end_noQ4, 110, 60),    # B: no Q4 in end window -> fails all_cq
  mk("CCC", "BQN", qs_start[1], 300, 10), mk("CCC", "BQN", qs_start[2:12], NA, 5, "below standalone threshold"),
  mk("CCC", "BQN", qs_end[1], 240, 10))                                         # C: one supported quarter per window
mw <- p5_market_windows(mf, P2_ISLAND)
A <- mw[mw$origin == "AAA", ]; B <- mw[mw$origin == "BBB", ]; C <- mw[mw$origin == "CCC", ]
check("U01", "market windows: window median, ratio and pax (all statuses) per market",
      near(A$median_start, 200) && near(A$median_end, 150) && near(A$ratio, -0.25) && A$pax_start == 1200 && C$pax_start == 10 + 11 * 5 && C$n_sup_start == 1)
check("U02", "eligibility: primary needs >= 6 quarters and every calendar quarter; strict >= 9; loose (E1) >= 1",
      identical(p5_eligible(mw, "primary"), mw$origin == "AAA") && identical(p5_eligible(mw, "strict"), mw$origin == "AAA") &&
      identical(p5_eligible(mw, "loose"), rep(TRUE, 3)), detail = paste(mw$origin, collapse = ","))
check("U03", "unit filter: SJU table holds only SJU markets", setequal(p5_market_windows(mf, "SJU")$origin, c("AAA", "BBB")))

# ---------------------------------------------------------------- weighted summaries
x <- tibble(ratio = c(-0.30, 0.10, -0.05), pax_start = c(100, 10, 50), pax_end = c(10, 100, 50))
s_start <- p5_dx1_summary(x, rep(TRUE, 3), "start"); s_end <- p5_dx1_summary(x, rep(TRUE, 3), "end"); s_none <- p5_dx1_summary(x, rep(TRUE, 3), "none")
check("U04", "weighted median by start weights (canonical wquantile) = -0.30; end weights = +0.10; unweighted = -0.05",
      near(s_start$change, -0.30) && near(s_end$change, 0.10) && near(s_none$change, -0.05) && s_start$markets_lower == 2 && s_start$markets_higher == 1)
check("U05", "summary bands use the preregistered level bands", s_start$band == "large" && s_none$band == "moderate" && p5_dx1_summary(x, rep(FALSE, 3))$markets == 0)

# ---------------------------------------------------------------- [C1] coverage
fc <- bind_rows(tibble(unit = P2_ISLAND, era = "DB1B", period_q = qs_start, sampled_pax = 200),
                tibble(unit = P2_ISLAND, era = "DB1B", period_q = qs_end, sampled_pax = 400))
cv <- p5_dx1_coverage(mw, p5_eligible(mw, "primary"), fc, mf, P2_ISLAND)
check("U06", "[C1] coverage: cohort pax over the unit's fare-cell sampled pax (primary) and over all market rows (secondary)",
      near(cv$coverage_primary[cv$side == "start"], 1200 / 2400) && near(cv$coverage_primary[cv$side == "end"], 1440 / 4800) &&
      near(cv$coverage_secondary[cv$side == "start"], 1200 / (1200 + 600 + 65)))

# ---------------------------------------------------------------- §2 classification
v_ok <- c(V1 = -0.20, V2 = -0.15, V3 = -0.22, V4 = -0.18, V5 = -0.25)
check("U07", "classify: confirms (primary lower beyond small band, all V1-V5 lower beyond it, coverage >= 50%)", p5_dx1_classify(-0.20, v_ok, 0.6, 0.55, 40) == "confirms")
check("U08", "classify: qualifies when one variant is within the small band", p5_dx1_classify(-0.20, replace(v_ok, "V2", -0.03), 0.6, 0.6, 40) == "qualifies")
check("U09", "classify: qualifies when coverage is below 50% in one window", p5_dx1_classify(-0.20, v_ok, 0.45, 0.60, 40) == "qualifies")
check("U10", "classify: qualifies when a variant is missing (NA counts as not agreeing)", p5_dx1_classify(-0.20, replace(v_ok, "V4", NA), 0.6, 0.6, 40) == "qualifies")
check("U11", "classify: contradicts when the primary is within the small band or higher",
      p5_dx1_classify(-0.04, v_ok, 0.6, 0.6, 40) == "contradicts" && p5_dx1_classify(0.08, v_ok, 0.6, 0.6, 40) == "contradicts")
check("U12", "classify: insufficient with < 10 markets, coverage < 25%, or no primary",
      p5_dx1_classify(-0.20, v_ok, 0.6, 0.6, 9) == "insufficient" && p5_dx1_classify(-0.20, v_ok, 0.20, 0.6, 40) == "insufficient" &&
      p5_dx1_classify(NA, v_ok, 0.6, 0.6, 40) == "insufficient")

# ---------------------------------------------------------------- E1 reproduction
e1 <- tibble(origin = c("AAA", "BBB", "CCC"), dest = c("SJU", "SJU", "BQN"), direction = c(-1, 1, -1), thin = c(FALSE, FALSE, TRUE))
check("U13", "E1 check: loose rule reproduces the unweighted direction counts; a mismatch is reported, not forced",
      p5_e1_check(mw, e1)$reproduced && !p5_e1_check(mw, mutate(e1, direction = -1))$reproduced)

# ---------------------------------------------------------------- T1c variants (I-DX-4)
yrs <- 2011:2024
links <- tibble(unit = P2_ISLAND, quarter = 1L, p1 = paste0(yrs - 1, "Q1"), p2 = paste0(yrs, "Q1"), eligible = TRUE,
                largest_weight_multiplier = 2, top_market_share = 0.2, basket_markets = 40, excluded_share_p1 = 0.01, excluded_share_p2 = 0.01,
                c1_observed_all = 0, c2_observed_common = 0, c3_reweighted_common = c(-0.02, -0.02, 0.01, -0.01, 0.02, -0.03, -0.02, -0.01, -0.02, -0.40, 0.30, 0.10, 0.03, -0.01))
links$largest_weight_multiplier[yrs == 2015] <- 50                              # unusable for C3 under Q6 primary (w1 = 10)
va <- p5_t1c_variant(links, P2_ISLAND, "all"); vn <- p5_t1c_variant(links, P2_ISLAND, "no_pandemic"); vw <- p5_t1c_variant(links, P2_ISLAND, "window_years")
check("U14", "T1c 'all' applies the frozen Q6 primary usability (13 of 14 links usable)", va$links == 13 && va$links_up == 4 && va$links_down == 9)
check("U15", "V6 drops links whose p1 or p2 lies in 2020-2021 (p2 = 2020, 2021, 2022)", vn$links == 10 && near(vn$median_link_change, median(links$c3_reweighted_common[!yrs %in% c(2015, 2020, 2021, 2022)])))
check("U16", "V7 keeps links with p2 in 2011, 2012, 2023, 2024 only", vw$links == 4 && near(vw$median_link_change, median(c(-0.02, -0.02, 0.03, -0.01))))

# ---------------------------------------------------------------- DX2a persistence
ann <- function(v, y = 2010:2025) tibble(unit = "X", year = y, defined = TRUE, amplitude = v)
up <- ann(seq(0.40, 0.55, length.out = 16))
pa <- p5_dx2a(up, "X", "amplitude", 2010:2012, 2023:2025, 2L, 2022:2025, 3L, 1, "cap")$summary
check("U17", "DX2a: steady rise -> persistent (slope sign = L6, leave-one-out in the same band, post-2021 above start median)",
      pa$classification == "persistent" && pa$post_years_above_start == 4 && pa$theil_sen_slope_pp_per_year > 0)
noisy <- ann(c(0.40, 0.42, 0.41, 0.30, 0.31, 0.29, 0.30, 0.31, 0.30, 0.29, 0.30, 0.31, 0.30, 0.47, 0.41, 0.48))
pn <- p5_dx2a(noisy, "X", "amplitude", 2010:2012, 2023:2025, 2L, 2022:2025, 3L, 1, "cap")$summary
check("U18", "DX2a: a rise carried by isolated years (slope opposite to L6 or post-2021 years not above) -> unstable", pn$classification == "unstable")
check("U19", "DX2a: wrong frozen sign alone makes a steady rise unstable",
      p5_dx2a(up, "X", "amplitude", 2010:2012, 2023:2025, 2L, 2022:2025, 3L, -1, "cap")$summary$classification == "unstable")

# ---------------------------------------------------------------- DX2b absolute vs relative
mkcs <- function(start_seats, end_seats) bind_rows(lapply(2010:2025, function(y) {
  s <- if (y <= 2012) start_seats else if (y >= 2023) end_seats else start_seats
  tibble(unit = "X", year = y, month = 1:12, seats = s, seasonal_ratio = s / mean(s)) }))
base <- c(100, 90, 110, 100, 100, 110, 120, 105, 70, 75, 85, 110)
grow <- base * c(1.5, 1.4, 1.6, 1.5, 1.5, 1.6, 1.7, 1.5, 1.2, 1.25, 1.35, 1.7)
r1 <- p5_dx2b(mkcs(base, grow), "X")
check("U20", "DX2b: lean = 3 lowest start shares (Sep, Oct, Nov), peak = 3 highest (Jul, Mar/Jun/Dec ties by month)",
      r1$summary$lean_months == "Sep+Oct+Nov" && grepl("Jul", r1$summary$peak_months))
check("U21", "DX2b: every month gained, lean gained less -> pre-specified wording", r1$summary$every_month_gained && grepl("^Every month had more scheduled seats; the lean months gained less", r1$summary$wording))
lose <- grow; lose[9] <- 60
r2 <- p5_dx2b(mkcs(base, lose), "X")
check("U22", "DX2b: a lean month that lost seats is named", !r2$summary$every_month_gained && r2$summary$lean_months_lost == "Sep" && grepl("^In September", r2$summary$wording))

r3 <- p5_dx2b(mutate(mkcs(base, lose), month = as.character(month)), "X")
check("U22b", "DX2b: month read as text (as p2_read does) still gives month names and the same groups (regression, PGH_11 first run)",
      r3$summary$lean_months == "Sep+Oct+Nov" && r3$summary$lean_months_lost == "Sep" && grepl("^In September", r3$summary$wording) && identical(r3$months$month, 1:12))

# ---------------------------------------------------------------- DX2c fare levels vs seasonal ratios
fcq <- function(lv_start, lv_end) bind_rows(lapply(c(2010:2012, 2022:2024), function(y) tibble(unit = "X", era = "DB1B", computed = TRUE,
  period_q = paste0(y, "Q", 1:4), median_real = if (y <= 2012) lv_start else lv_end)))
fsq <- bind_rows(lapply(c(2010:2012, 2022:2024), function(y) tibble(unit = "X", era = "DB1B", year = y, quarter = 1:4, seasonal_ratio = c(1.05, 0.98, 0.95, 1.02))))
c1 <- p5_dx2c(fcq(c(260, 240, 230, 250), c(200, 180, 175, 190)), fsq, "X")
check("U23", "DX2c: every quarter lower beyond the small band -> pre-specified wording", c1$summary$all_quarters_lower && grepl("^The typical fare was lower in every season", c1$summary$wording))
c2 <- p5_dx2c(fcq(c(260, 240, 230, 250), c(255, 180, 175, 190)), fsq, "X")
check("U24", "DX2c: one quarter within the small band -> wording does not apply", !c2$summary$all_quarters_lower && c2$summary$quarters_lower_beyond_small == 3)

# ---------------------------------------------------------------- DX3 scope and comparability ([C2])
t1 <- tibble(YEAR = 2010L, MONTH = 1L,
  ORIGIN_STATE_ABR = c("NY", "NY", "PR", "FL", "VI", "TX", "CA", "NY", "VI", "GU"),
  DEST_STATE_ABR   = c("FL", "PR", "NY", "VI", "PR", "CA", "TX", "FL", "NY", "CA"),
  CLASS = c("F", "F", "F", "F", "F", "L", "F", "F", "F", "F"), SEATS = c(100, 50, 40, 30, 20, 999, 0, 10, 7, 5))
sc <- p5_t100_scope(t1) |> group_by(scope) |> summarise(seats = sum(seats))
check("U25", "[C2] scopes: national = both endpoints in 50 states + DC (PR, VI excluded; class F; seats > 0); pr_in; pr_both",
      sc$seats[sc$scope == "national"] == 110 && sc$seats[sc$scope == "pr_in"] == 50 && sc$seats[sc$scope == "pr_both"] == 90)
mon <- bind_rows(lapply(c("national", "pr_in", "pr_both"), function(s) bind_rows(lapply(c(2010:2012, 2023:2025), function(y) {
  k <- if (y <= 2012) 1 else if (s == "national") 1.2 else 1.6
  amp <- if (y <= 2012) c(1, 1, 1, 1, 1, 1, 1.3, 1, 0.7, 1, 1, 1) else c(1, 1, 1, 1, 1, 1, 1.4, 1, 0.6, 1, 1, 1)
  tibble(scope = s, year = y, month = 1:12, seats = 1000 * k * amp * if (s == "pr_both") 2 else 1) }))))
cmp <- p5_dx3_compare(mon)
p1s <- c(start = cmp$windows$seats_start[cmp$windows$scope == "pr_in"], end = cmp$windows$seats_end[cmp$windows$scope == "pr_in"])
k_ok <- p5_dx3_classify(cmp$windows, p1s)
check("U26", "DX3: amplitude = (max - min) / mean monthly seats; comparable when every [C2] check passes; I-DX-6 relative-difference rule",
      near(cmp$annual$amplitude[cmp$annual$scope == "pr_in" & cmp$annual$year == 2010], 0.6) && k_ok$classification == "comparable" &&
      grepl("faster than", k_ok$seats_wording) && grepl("about as much as", k_ok$amp_wording))
check("U27", "DX3: insufficient when pr_in does not reproduce the Phase 1 window seats", p5_dx3_classify(cmp$windows, p1s * 1.02)$classification == "insufficient")
w_dir <- cmp$windows; w_dir$seats_change[w_dir$scope == "pr_both"] <- -0.30
check("U28", "DX3: insufficient when the direction check (pr_in vs pr_both) disagrees", p5_dx3_classify(w_dir, p1s)$classification == "insufficient")
w_yr <- cmp$windows; w_yr$years_ok[w_yr$scope == "national"] <- 5L
check("U29", "DX3: insufficient when a window year is incomplete", p5_dx3_classify(w_yr, p1s)$classification == "insufficient")

# ---------------------------------------------------------------- guards
check("U30", "R8 column guard (frozen p2_assert_r8) rejects a mean/max/min fare column", errs(p2_assert_r8(tibble(max_fare = 1), "x")) && !errs(p2_assert_r8(tibble(change = 1), "x")))
check("U31", "p5_dx.R refuses to load without the frozen Phase 2 functions",
      { e <- new.env(parent = baseenv()); inherits(tryCatch(sys.source(Sys.getenv("PGH_DX_SRC", path(ROOT, "R/functions/p5_dx.R")), envir = e), error = function(x) x), "error") })

check("U32", "every DX output table passes the frozen R8 column guard (regression: post_min, PGH_11 first run)", {
  tabs <- list(mw, s_start, cv, va, pa, p5_dx2a(up, "X", "amplitude", 2010:2012, 2023:2025, 2L, 2022:2025, 3L, 1, "cap")$loo,
               r1$months, r1$summary, c1$quarters, c1$summary, cmp$windows, cmp$annual, k_ok$checks)
  all(vapply(tabs, function(d) !errs(p2_assert_r8(d, "x")), logical(1))) })

res <- bind_rows(results); dir_create(path(ROOT, "tests/phase5/dx"))
write_csv(res, path(ROOT, "tests/phase5/dx/last_dx_results.csv"))
cat(sprintf("DX tests: %d pass, %d fail\n", sum(res$result == "PASS"), sum(res$result == "FAIL")))
if (any(res$result == "FAIL")) { print(res[res$result == "FAIL", ], width = 200); quit(status = 1) }
