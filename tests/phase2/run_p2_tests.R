# =============================================================================
# PGH · Phase 2 tests (offline, synthetic data only) — P2-2
# Run from the project root:   Rscript tests/phase2/run_p2_tests.R
# U01-U23: rules on small frames with known answers (windows, W-f, bands, Q6,
# T1b/T1c/T1d, MRSD, amplitude, Theil-Sen, lens statuses, steps 1-5, rules F,
# C, H4, H0, Q6-5, guards). E01-E14: a synthetic Phase 1 project (11 eligible
# files with the Phase 1 schemas and a Build B-style manifest) run through
# stage A and stage B with stubbed git and frozen checks. Named consistency
# cases (preregistration §11 P2-2): C1 = U05 + E07, C2 = U19 + E05, C3 = E08.
# PGH_P2_SRC (optional) points to an alternative p2_tests.R (mutation testing).
# No real data is read; nothing is written outside a temporary directory except
# tests/phase2/last_p2_results.csv.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
sys.source(Sys.getenv("PGH_P2_SRC", path(ROOT, "R/functions/p2_tests.R")), envir = globalenv())
results <- list()
check <- function(id, scenario, ok, detail = "") {
  ok <- tryCatch(isTRUE(ok), error = function(e) { detail <<- paste("error:", conditionMessage(e)); FALSE })
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (ok) "PASS" else "FAIL", detail = paste(as.character(detail), collapse = " "))
}
safe <- function(expr) tryCatch(expr, error = function(e) structure(NA, err = conditionMessage(e)))
near <- function(a, b, tol = 1e-10) isTRUE(length(a) == length(b) && all(abs(a - b) < tol))
errs <- function(expr) inherits(tryCatch(expr, error = function(e) e), "error")
tmp <- path(tempdir(), paste0("pgh_p2_", sample.int(1e8, 1))); dir_create(tmp)

# =============================================================== unit tests
# U01 windows: composition and balance (§5 table)
qc <- function(a, b) tabulate(as.integer(substr(q_seq(a, b), 6, 6)), 4)
check("U01", "Fare windows: primary 3/3/3/3 per calendar quarter, two-year 2/2/2/2, four-year 4/4/4/4 (both sides); fare-aligned access end window 36 months, 3 of each month",
      all(qc("2010Q1", "2012Q4") == 3) && all(qc("2022Q3", "2025Q2") == 3) && all(qc("2010Q1", "2011Q4") == 2) && all(qc("2023Q3", "2025Q2") == 2) &&
        all(qc("2010Q1", "2013Q4") == 4) && all(qc("2021Q3", "2025Q2") == 4) &&
        all(tabulate(as.integer(substr(unlist(P2_FARE_ALIGNED_ACCESS$end), 6, 7)), 12) == 3) && length(unlist(P2_FARE_ALIGNED_ACCESS$end)) == 36)

# U02 W-a/W-b sufficiency: >= 9 of 12 and >= 2 per calendar quarter; value = median of supported F1
fcw <- tibble(unit = "SJU", era = "DB1B", period_q = q_seq("2010Q1", "2012Q4"), computed = TRUE, median_real = 100 + seq_len(12))
cv_full <- p2_fare_window_cover(fcw, "SJU", P2_FARE_WINDOWS$primary, "start")
fc9 <- fcw; fc9$computed[fc9$period_q %in% c("2010Q1", "2011Q1", "2012Q1")] <- FALSE            # 9 supported but Q1 has 0
fc9b <- fcw; fc9b$computed[fc9b$period_q %in% c("2010Q1", "2011Q2", "2012Q3")] <- FALSE          # 9 supported, every quarter >= 2
fc8 <- fc9b; fc8$computed[fc8$period_q == "2010Q4"] <- FALSE                                     # 8 supported
check("U02", "W-b: 12/12 sufficient and balanced; 9 supported with a calendar quarter at 0 insufficient; 9 with >= 2 per quarter sufficient but unbalanced; 8 insufficient; W-a value = median of supported F1",
      cv_full$sufficient && cv_full$balanced && !p2_fare_window_cover(fc9, "SJU", P2_FARE_WINDOWS$primary, "start")$sufficient &&
        p2_fare_window_cover(fc9b, "SJU", P2_FARE_WINDOWS$primary, "start")$sufficient && !p2_fare_window_cover(fc9b, "SJU", P2_FARE_WINDOWS$primary, "start")$balanced &&
        !p2_fare_window_cover(fc8, "SJU", P2_FARE_WINDOWS$primary, "start")$sufficient &&
        near(p2_fare_window_value(fcw, "SJU", P2_FARE_WINDOWS$primary, "start"), median(100 + 1:12)) && is.na(p2_fare_window_value(fc8, "SJU", P2_FARE_WINDOWS$primary, "start")))

# U03 W-c annual totals and origins; fare-aligned blocks
mths <- ym_seq("2010-01", "2025-12")
amu <- tibble(unit = "SJU", month = mths, month_status = "service", seats = as.integer(substr(mths, 1, 4)) - 2000 + as.integer(substr(mths, 6, 7)),
              nonstop_origins = rep(c(5, 6, 7), length.out = length(mths)), departures_performed = 1)
tot <- function(y) sum(y - 2000 + 1:12)
blk <- function(a, b) { m <- ym_seq(a, b); sum(as.integer(substr(m, 1, 4)) - 2000 + as.integer(substr(m, 6, 7))) }
check("U03", "W-c: window value = median of complete calendar-year totals; origins = median of monthly counts; fare-aligned end window = median of three July-June block totals; an incomplete year makes the window missing",
      near(p2_access_window_value(amu, "SJU", 2010:2012, "seats"), tot(2011)) && near(p2_access_window_value(amu, "SJU", 2023:2025, "nonstop_origins"), 6) &&
        near(p2_access_aligned_value(amu, "SJU", P2_FARE_ALIGNED_ACCESS$end, "seats"), median(c(blk("2022-07", "2023-06"), blk("2023-07", "2024-06"), blk("2024-07", "2025-06")))) &&
        is.na(p2_access_window_value(amu[amu$month != "2011-05", ], "SJU", 2010:2012, "seats")))

# U04 bands at the boundaries (§9)
check("U04", "Bands: level |x| < 5% small, 5% to < 10% moderate, >= 10% large (boundaries exact, both signs); amplitude 10%/20%",
      identical(p2_band(c(0.0499, 0.05, -0.0999, 0.10, -0.25), "level"), c("small", "moderate", "moderate", "large", "large")) &&
        identical(p2_band(c(0.099, 0.10, 0.199, -0.20), "amplitude"), c("small", "moderate", "moderate", "large")))

# U05 (C1) W-f, all four cases
wf <- p2_rel_change(c(0, 0, 10, NA, 10), c(0, 7, 0, 3, NA))
check("U05", "C1 / W-f: 0->0 unchanged (change 0, small band by convention, not insufficient); 0->positive undefined and insufficient; positive->0 = -100%; missing start or end insufficient",
      wf$change[1] == 0 && !wf$wf_insufficient[1] && p2_band(wf$change[1], "level") == "small" && is.na(wf$change[2]) && wf$wf_insufficient[2] &&
        wf$change[3] == -1 && !wf$wf_insufficient[3] && all(wf$wf_insufficient[4:5]))

# U06 Q6 flags at the boundaries and usability table (§6)
lk6 <- tibble(unit = "SJU", quarter = 1L, p1 = "2015Q1", p2 = "2016Q1", eligible = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
              largest_weight_multiplier = c(9.99, 10, 2, 2, 2, 12, 50), top_market_share = c(0.2, 0.2, 0.5, 0.2, 0.2, 0.2, 0.9),
              basket_markets = c(10, 10, 10, 9, 10, 9, 3), excluded_share_p1 = c(0.1, 0.1, 0.1, 0.1, 0.51, 0.1, 0.9), excluded_share_p2 = c(0.5, 0.1, 0.1, 0.1, 0.1, 0.1, 0.9))
f6 <- p2_q6_flags(lk6, P2_Q6_PRIMARY)
check("U06", "Q6 primary cut-offs: W1 at multiplier >= 10 (9.99 not); W2 at share >= 0.50; W3 at basket < 10 (10 not); W4 at excluded > 0.50 (0.50 not); usability: W1 -> C3 not usable; W2/W4 -> C2, C3 not usable; W3 only -> qualified, all usable; ineligible -> nothing usable",
      identical(f6$tier, c("strong", "weak for C3", "weak for C2, C3", "qualified", "weak for C2, C3", "weak for C3", "not eligible")) &&
        identical(f6$usable_c3, c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)) && identical(f6$usable_c2, c(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE)) &&
        identical(f6$usable_c1, c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)) && !any(f6[7, c("w1", "w2", "w3", "w4")] == TRUE))
alt <- p2_q6_configs()
f6a <- p2_q6_flags(lk6, alt[["w1=5"]]); f6b <- p2_q6_flags(lk6, alt[["w3=20"]])
check("U07", "Alternative cut-offs frozen (8 configurations, one flag varied at a time): w1=5 flags multipliers 9.99 and 10; w3=20 flags every eligible basket; primary values unchanged by the alternatives",
      length(alt) == 9 && identical(names(alt)[1], "primary") && sum(f6a$w1) == 3 && all(f6b$w3[f6b$eligible]) && identical(P2_Q6_PRIMARY, list(w1 = 10, w2 = 0.50, w3 = 10, w4 = 0.50)))
cov6 <- p2_q6_coverage(f6, "primary")
check("U08", "Q6-6 coverage: counts and proportions of eligible links per flag, tier and usability",
      cov6$eligible_links == 6 && cov6$w1_n == 2 && cov6$w2_n == 1 && cov6$w3_n == 2 && cov6$w4_n == 1 && cov6$usable_c3_n == 2 && near(cov6$usable_c3_prop, 2 / 6) &&
        cov6$not_usable_c2_n == 2 && cov6$strong_n == 1 && cov6$qualified_n == 1)

# U09 T1b spans (S-2, S-4, Q6-2) and minimum evidence
mkch <- function(seg_break_year = NA) bind_rows(lapply(1:4, function(q) tibble(unit = "SJU", quarter = q, year = 2010:2025,
  segment = if (!is.na(seg_break_year) && q == 2) ifelse(2010:2025 < seg_break_year, 1L, 2L) else 1L,
  index_c1 = 100 * 1.03^(0:15), index_c2 = 100 * 1.02^(0:15), index_c3 = 100 * 1.01^(0:15))))
mkfl <- function(bad_q = NA, bad_year = NA) { g <- expand_grid(quarter = 1:4, y = 2011:2025) |> mutate(unit = "SJU", p1 = paste0(y - 1, "Q", quarter), p2 = paste0(y, "Q", quarter))
  g |> mutate(eligible = TRUE, usable_c1 = TRUE, usable_c2 = TRUE, usable_c3 = !(quarter %in% bad_q & y == bad_year)) |> select(-y) }
sp <- p2_t1b_spans(mkch(2018), mkfl(3, 2016), "SJU", "C3")
check("U09", "T1b: a segment break between 2011 and 2024 makes that chain unavailable (S-4); a C3-unusable link in the span makes it unclean (Q6-2); clean chains give index(2024)/index(2011) - 1; minimum evidence >= 2 clean chains",
      identical(sp$clean, c(TRUE, FALSE, FALSE, TRUE)) && grepl("S-4", sp$reason[2]) && grepl("Q6-2", sp$reason[3]) && p2_t1b_min_ok(sp) &&
        near(p2_t1b_values(mkch(2018), sp, "C3")$value, rep(1.01^13 - 1, 2)) && !p2_t1b_min_ok(sp[c(1, 2, 3), ] |> mutate(clean = c(TRUE, FALSE, FALSE))))
# U10 T1c minimum evidence buckets
lkc <- function(years) tibble(unit = "SJU", quarter = 1L, p1 = paste0(years - 1, "Q1"), p2 = paste0(years, "Q1"), eligible = TRUE, usable_c1 = TRUE, usable_c2 = TRUE, usable_c3 = TRUE)
check("U10", "T1c minimum evidence: >= 8 usable C3 links with p2 in 2011-2024 and >= 1 in each of 2011-2014, 2015-2019, 2022-2024 (2020-2021 count toward 8 only)",
      p2_t1c_min_ok(p2_t1c_links(lkc(c(2011, 2012, 2015, 2016, 2020, 2021, 2022, 2023)), "SJU", "C3")) &&
        !p2_t1c_min_ok(p2_t1c_links(lkc(c(2011, 2012, 2013, 2015, 2016, 2017, 2020, 2021)), "SJU", "C3")) &&
        !p2_t1c_min_ok(p2_t1c_links(lkc(c(2011, 2015, 2016, 2022, 2023, 2024, 2025)), "SJU", "C3")))
# U11 T1d matched comparisons, order of operations, non-additivity
lkd <- tibble(unit = "SJU", quarter = 1L, p1 = paste0(2010:2019, "Q1"), p2 = paste0(2011:2020, "Q1"), eligible = TRUE,
              c1_observed_all = c(0.10, 0.02, 0.30, 0.05, 0.20, 0.01, 0.15, 0.40, 0.03, 0.07), c2_observed_common = c(0.05, 0.10, 0.01, 0.20, 0.00, 0.12, 0.02, 0.30, 0.06, 0.04),
              c3_reweighted_common = c(0.01, -0.15, -0.10, 0.10, 0.18, -0.02, 0.00, 0.25, 0.09, 0.01),
              largest_weight_multiplier = c(2, 2, 2, 2, 2, 2, 2, 2, 2, 50), top_market_share = 0.1, basket_markets = 20, excluded_share_p1 = 0.1, excluded_share_p2 = 0.1)
fld <- p2_q6_flags(lkd, P2_Q6_PRIMARY); t1d <- p2_t1d(lkd, mkch()[0, ], fld, "SJU") |> filter(source == "T1c matched links")
m9 <- lkd[1:9, ]
check("U11", "T1d: matched C3-usable links only (the W1 link excluded from all three comparisons); differences taken within each link, then the median; medians of differences not additive (here median(d_avail) + median(d_mix) != median(C1 - C3))",
      t1d$matched == 9 && t1d$unmatched == 1 && near(t1d$median_d_avail, median(m9$c1_observed_all - m9$c2_observed_common)) &&
        near(t1d$median_d_mix, median(m9$c2_observed_common - m9$c3_reweighted_common)) && near(t1d$median_c3, median(m9$c3_reweighted_common)) &&
        abs(t1d$median_d_avail + t1d$median_d_mix - median(m9$c1_observed_all - m9$c3_reweighted_common)) > 1e-6 && grepl("not additive", t1d$label))
# U12 MRSD with the frozen F3 denominator (not a median of quarterly medians)
qv <- c(90, 100, 110, 140); f3 <- 112                                                             # frozen F3 differs from median(qv) = 105
fsx <- tibble(unit = "SJU", era = "DB1B", year = 2015L, quarter = 1:4, period_q = paste0("2015Q", 1:4), seasonal_ratio = qv / f3)
fcx <- tibble(unit = "SJU", era = "DB1B", period_q = paste0("2015Q", 1:4), computed = TRUE, median_real = qv)
fax <- tibble(unit = "SJU", era = "DB1B", year = 2015L, median_real_year = f3)
mr <- p2_fare_mrsd(fsx, fcx, fax)
check("U12", "T3b MRSD = median over quarters of |S2 - 1| using the frozen S2 (denominator F3 = frozen median_real_year), not a median of the quarterly medians; T3c fare = median |F1 - F3| in dollars; T3d = quarters above the annual median",
      near(mr$mrsd, median(abs(qv / f3 - 1))) && abs(mr$mrsd - median(abs(qv / median(qv) - 1))) > 1e-6 && near(mr$abs_dev_dollars, median(abs(qv - f3))) &&
        mr$quarters_above_annual == "4" && !grepl(P2_R8_PATTERN, paste(names(mr), collapse = " ")))
# U13 capacity relative amplitude (non-fare), absolute range, peak/trough
sx <- c(120, 110, 100, 90, 85, 90, 110, 110, 85, 80, 90, 120)
csx <- tibble(unit = "SJU", year = 2015L, month = 1:12, seats = sx, seasonal_ratio = sx / mean(sx))
ra <- p2_cap_amplitude(csx)
check("U13", "T3a = max - min of frozen S1 = (max - min seats) / mean monthly seats; T3c capacity = max - min seats; T3d peak and trough month; a year with an undefined ratio has no amplitude",
      near(ra$amplitude, (120 - 80) / mean(sx)) && ra$abs_range_seats == 40 && ra$peak_month == 1 && ra$trough_month == 10 &&
        is.na(p2_cap_amplitude(mutate(csx, seasonal_ratio = replace(seasonal_ratio, 3, NA)))$amplitude))
# U14 Theil-Sen
check("U14", "L6 Theil-Sen slope = median of pairwise slopes (robust to one outlier); fewer than two points -> NA",
      near(p2_theil_sen(1:5, c(1, 2, 3, 4, 100)), 1) && is.na(p2_theil_sen(1, 2)) && near(p2_theil_sen(c(2010, 2011, 2012), c(3, 2, 1)), -1))
# U15 lens statuses and composites
check("U15", "Lens components: sized Agree/Disagree beyond the small band, Neutral within, Unavailable if NA; sign-only; L1 any-Disagree rule; L2-L4 majority with ties Neutral and Unavailable ignored",
      identical(p2_status_sized(c(0.06, -0.06, 0.04, NA), 1, 0.05), c("Agree", "Disagree", "Neutral", "Unavailable")) &&
        identical(p2_status_sign(c(1, -1, 0, NA), -1), c("Disagree", "Agree", "Neutral", "Unavailable")) && identical(p2_count_sign(c(6, 4, 5), c(4, 6, 5)), c(1, -1, 0)) &&
        p2_lens_l1(c("Agree", "Disagree")) == "Disagree" && p2_lens_l1(c("Agree", "Neutral")) == "Agree" && p2_lens_l1(c("Neutral", "Unavailable")) == "Neutral" &&
        p2_lens_l1(c("Unavailable", "Unavailable")) == "Unavailable" && p2_lens_majority(c("Agree", "Disagree", "Unavailable")) == "Neutral" &&
        p2_lens_majority(c("Agree", "Agree", "Disagree")) == "Agree" && p2_lens_majority(c("Unavailable", "Unavailable")) == "Unavailable")
# U16 steps 1-5, incl. the reviewer's example
L <- function(...) c(...)
o <- function(...) p2_outcome(...)$outcome
check("U16", "Steps 1-5: insufficient first; small or opposite -> Not supported; caps (a) two Disagree, (b) no Agree, (c) cut-off sensitive, (d) rule-F lens not Agree -> Limited; else Supported. Example: +12%, adequate evidence, fixed-basket lens Disagree, other lenses agree -> Limited support",
      o(FALSE, 0.5, "level", 1, L(L1 = "Agree")) == "Insufficient evidence" && o(TRUE, 0.04, "level", 1, L(L1 = "Agree")) == "Not supported" &&
        o(TRUE, -0.12, "level", 1, L(L1 = "Agree")) == "Not supported" && o(TRUE, 0.12, "level", 1, L(L1 = "Disagree", L3 = "Disagree", L6 = "Agree")) == "Limited support" &&
        o(TRUE, 0.12, "level", 1, L(L1 = "Neutral", L6 = "Unavailable")) == "Limited support" && o(TRUE, 0.12, "level", 1, L(L1 = "Agree"), TRUE) == "Limited support" &&
        o(TRUE, 0.12, "level", 1, L(L1 = "Agree", L2 = "Agree", L3 = "Agree", L6 = "Agree"), FALSE, "Disagree") == "Limited support" &&
        o(TRUE, 0.12, "level", 1, L(L1 = "Agree", L2 = "Disagree", L6 = "Agree"), FALSE, "Agree") == "Supported" &&
        o(TRUE, -0.07, "level", -1, L(L1 = "Agree")) == "Supported" && p2_outcome(TRUE, 0.12, "level", 1, L(L1 = "Agree"), FALSE, "Unavailable")$caps == "d")
# U17 rule C (exhaustive table)
OC <- P2_OUTCOMES; exp_c <- function(a, b) { o <- c(a, b)
  if (all(o == "Insufficient evidence")) "Insufficient evidence" else if (all(o == "Supported")) "Supported" else if (any(o %in% OC[1:2])) "Limited support" else "Not supported" }
gridc <- expand_grid(a = OC, b = OC)
check("U17", "Rule C over all 16 co-primary combinations: both Insufficient -> Insufficient; both Supported -> Supported; one Supported/Limited -> Limited (e.g. fare seasonality up, capacity down); otherwise Not supported",
      all(mapply(function(a, b) p2_rule_c(a, b) == exp_c(a, b), gridc$a, gridc$b)) && p2_rule_c("Supported", "Not supported") == "Limited support" &&
        p2_rule_c("Not supported", "Insufficient evidence") == "Not supported" && p2_rule_c("Supported", "Insufficient evidence") == "Limited support")
# U18 rules H4 and H0
check("U18", "Rule H4: island Insufficient first; island deterioration -> Not supported; else airport Supported -> Supported, Limited -> Limited, all Insufficient -> Insufficient, otherwise Not supported. Rule H0: insufficient; moderate/large deterioration -> Not supported; window/cut-off/rule-F sensitivity -> Limited; else Supported; co-primary combination",
      p2_rule_h4("Insufficient evidence", c("Supported", "Supported")) == "Insufficient evidence" && p2_rule_h4("Limited support", c("Supported")) == "Not supported" &&
        p2_rule_h4("Not supported", c("Not supported", "Supported")) == "Supported" && p2_rule_h4("Not supported", c("Limited support", "Not supported")) == "Limited support" &&
        p2_rule_h4("Not supported", c("Insufficient evidence", "Insufficient evidence")) == "Insufficient evidence" && p2_rule_h4("Not supported", c("Insufficient evidence", "Not supported")) == "Not supported" &&
        p2_rule_h0(FALSE, 0, "level", 1, FALSE) == "Insufficient evidence" && p2_rule_h0(TRUE, 0.06, "level", 1, FALSE) == "Not supported" &&
        p2_rule_h0(TRUE, 0.02, "level", 1, TRUE) == "Limited support" && p2_rule_h0(TRUE, -0.2, "level", 1, FALSE, TRUE) == "Limited support" &&
        p2_rule_h0(TRUE, 0.02, "level", 1, FALSE, FALSE, TRUE) == "Limited support" && p2_rule_h0(TRUE, -0.2, "level", 1, FALSE) == "Supported" &&
        p2_h0_combine("Supported", "Supported") == "Supported" && p2_h0_combine("Supported", "Not supported") == "Not supported" &&
        p2_h0_combine("Insufficient evidence", "Insufficient evidence") == "Insufficient evidence" && p2_h0_combine("Supported", "Insufficient evidence") == "Limited support")
# U19 (C2) Q6-5 without circularity
prov_s <- c(primary = "Supported", "w1=5" = "Supported", "w1=20" = "Limited support", "w2=0.33" = "Supported")
prov_n <- c(primary = "Supported", "w1=5" = "Supported", "w1=20" = "Supported")
prov_l <- c(primary = "Not supported", "w1=5" = "Limited support")
cs_s <- p2_cutoff_sensitivity(prov_s); cs_n <- p2_cutoff_sensitivity(prov_n); cs_l <- p2_cutoff_sensitivity(prov_l)
check("U19", "C2 / Q6-5: provisional outcomes (no sensitivity condition) compared across cut-offs; one differing alternative -> cut-off sensitive and the cap applied once (Supported -> Limited support), provisional outcomes retained; all equal -> not sensitive, not capped; a sensitive Not supported stays Not supported",
      cs_s$sensitive && cs_s$final == "Limited support" && identical(cs_s$provisional, prov_s) && !cs_n$sensitive && cs_n$final == "Supported" &&
        cs_l$sensitive && cs_l$final == "Not supported")
# U20 guards
check("U20", "Guards: restricted path refused (R2/R7); a DB1C or missing-era fare row inside the DB1B period refused, and a fare period after 2025Q2 refused (K2/K3); R8 rejects mean/max/min fare columns, allows median and range names; stage A rejects statistic columns",
      errs(p2_guard_path("data/processed/p1_fare_cells_db1c_restricted.csv")) && !errs(p2_guard_path("data/processed/p1_fare_cells.csv")) &&
        errs(p2_guard_fare(tibble(era = "DB1C", period_q = "2025Q1"), "x")) && errs(p2_guard_fare(tibble(era = NA_character_, period_q = "2015Q1"), "x")) && errs(p2_guard_fare(tibble(era = "DB1B", period_q = "2025Q3"), "x")) &&
        errs(p2_guard_fare(tibble(era = "DB1B", p1 = "2024Q3", p2 = "2025Q3"), "x")) && !errs(p2_guard_fare(tibble(era = "DB1B", period_q = "2025Q2"), "x")) &&
        errs(p2_assert_r8(tibble(max_fare = 1), "x")) && errs(p2_assert_r8(tibble(fare_mean = 1), "x")) && errs(p2_assert_r8(tibble(min = 1), "x")) &&
        !errs(p2_assert_r8(tibble(mrsd = 1, median_c3 = 1, abs_range_seats = 1, maximal = 1), "x")) &&
        errs(p2_assert_structural(tibble(unit = 1, median_real = 1), "x")) && !errs(p2_assert_structural(tibble(unit = 1, supported = 1), "x")))
# U21 W-f in seasonality assessments (C1, unit level): zero-to-zero -> Not supported (small), zero-to-positive -> Insufficient
z1 <- p2_simple_assess("H3", "seasonality", "SJU", c(P2_ISLAND, "SJU"), "T3a", "amplitude", 1, 0, 0, list(c(0, 0), c(0, 0)), numeric(), 2010:2025, rep(0, 16))
z2 <- p2_simple_assess("H3", "seasonality", "SJU", c(P2_ISLAND, "SJU"), "T3b", "amplitude", 1, 0, 0.1, list(c(0, 0.1), c(0, 0.1)), numeric(), 2010:2024, rep(0, 15))
z3 <- p2_simple_assess("H2", "access", "SJU", c(P2_ISLAND, "SJU"), "T2a", "level", -1, 100, 0, list(c(100, 0), c(100, 0)), numeric(), 2010:2025, 16:1)
check("U21", "C1 / W-f in assessments: zero-to-zero amplitude or MRSD -> unchanged, small band, Not supported (not Insufficient); zero-to-positive -> Insufficient evidence; positive-to-zero seats -> -100%, large decrease",
      z1$row$wf_status == "zero to zero (unchanged by convention)" && z1$outcome == "Not supported" && z1$row$band == "small" &&
        z2$outcome == "Insufficient evidence" && z2$row$wf_status == "zero start (undefined; insufficient)" && z3$row$change == -1 && z3$row$band == "large" && z3$outcome == "Supported")
# U23 (I-1) T1c direction: positive vs negative link counts, zero-change links neutral and reported separately
t1 <- p2_t1c_summary(c(0.02, 0.03, 0.01, -0.02, -0.01, 0, 0, 0, 0, 0))                          # 3 positive, 2 negative, 5 zero: share positive 0.3
t2 <- p2_t1c_summary(c(0, 0, 0, 0, 0, 0, 0, 0))
t3 <- p2_t1c_summary(c(0.01, -0.01, 0, 0, 0, 0, 0, 0, 0))
check("U23", "I-1: T1c direction compares positive and negative link counts directly; zero-change links counted separately and neutral. 3 positive / 2 negative / 5 zero -> positive (a share-of-positive rule, 0.3, would wrongly give negative); all zero -> Neutral; tie -> Neutral",
      t1$pos == 3 && t1$neg == 2 && t1$zero == 5 && p2_count_sign(t1$pos, t1$neg) == 1 && p2_status_sign(p2_count_sign(t1$pos, t1$neg), 1) == "Agree" &&
        p2_count_sign(t2$pos, t2$neg) == 0 && p2_status_sign(p2_count_sign(t2$pos, t2$neg), 1) == "Neutral" && t2$zero == 8 &&
        p2_count_sign(t3$pos, t3$neg) == 0 && is.na(p2_count_sign(NA, 1)))

# U22 integrity with stubbed git and frozen check
git_ok <- function(root, args) list(status = 0L, out = character())
git_dirty <- function(root, args) if (args[1] == "status" && "decisions" %in% args) list(status = 0L, out = " M decisions/2026-12-11_phase0b_decision.md") else list(status = 0L, out = character())
git_notanc <- function(root, args) if (args[1] == "merge-base") list(status = 1L, out = character()) else list(status = 0L, out = character())
frz_ok <- function(root) list(ok = TRUE, detail = "stub"); frz_bad <- function(root) list(ok = FALSE, detail = "stub")
noman <- p2_integrity(tmp, path(tmp, "none.csv"), git_ok, frz_ok)
check("U22", "Integrity (§3): missing inputs/manifest fail I4; HEAD not descending from phase1-closed fails I1; a modified approved decision record fails I3 (additions allowed); frozen baseline failure fails I6",
      noman$result[noman$id == "I4"] == "FAIL" && p2_integrity(tmp, path(tmp, "none.csv"), git_notanc, frz_ok)$result[1] == "FAIL" &&
        p2_integrity(tmp, path(tmp, "none.csv"), git_dirty, frz_ok)$result[3] == "FAIL" && p2_integrity(tmp, path(tmp, "none.csv"), git_ok, frz_bad)$result[6] == "FAIL")

# =============================================================== synthetic Phase 1 project (end to end)
UN <- c(P2_ISLAND, "SJU", "BQN", "PSE")
mk_project <- function(dir, fare_g = c(0.015, 0.015, 0.012, -0.004), seats_g = c(0.01, 0.01, -0.03, 0.002), amp_g = c(0.02, 0.02, 0.0, 0.0),
                       ns_bqn = FALSE, zero_amp_pse = FALSE) {
  names(fare_g) <- names(seats_g) <- names(amp_g) <- UN
  base <- c(220, 230, 190, 170); names(base) <- UN; sq <- c(0.96, 1.04, 1.02, 0.98)
  qs <- q_seq("2010Q1", "2025Q2")
  fc <- expand_grid(unit = UN, period_q = qs) |> mutate(year = as.integer(substr(period_q, 1, 4)), quarter = as.integer(substr(period_q, 6, 6)),
    era = "DB1B", source = "DB1B", population = "Pop A", in_denominator = TRUE, fare_status = "supported", sampled_pax = 500L,
    computed = !(unit == "BQN" & period_q %in% c("2020Q2", "2020Q3", "2020Q4")),
    median_real = round(base[unit] * (1 + fare_g[unit] * (year - 2010)) * sq[quarter], 4)) |>
    mutate(median_real = ifelse(computed, median_real, NA), fare_status = ifelse(computed, "supported", "insufficient sample"),
           p25_real = median_real * 0.8, p75_real = median_real * 1.3, iqr_ratio = 1.625, nonstop_share = 0.6, origin_markets = 20L,
           origin_top1_share = 0.3, origin_top3_share = 0.6, origin_hhi = 0.15, note = "") |>
    select(unit, era, period_q, source, population, year, quarter, in_denominator, fare_status, sampled_pax, computed, median_real, p25_real, p75_real,
           iqr_ratio, nonstop_share, origin_markets, origin_top1_share, origin_top3_share, origin_hhi, note)
  fa <- fc |> group_by(unit, era, year, source, population) |> summarise(quarters_supported = sum(computed), n_q = n(), sampled_pax_year = sum(sampled_pax),
    median_real_year = if (sum(computed) > 0) round(median(median_real, na.rm = TRUE) * 1.01, 4) else NA_real_, .groups = "drop") |>
    mutate(annual_status = ifelse(n_q == 4L, "supported", "partial era-year (not eligible)"), median_real_year = ifelse(n_q == 4L, median_real_year, NA)) |>
    select(unit, era, year, source, population, annual_status, quarters_supported, sampled_pax_year, median_real_year)
  fs <- fc |> filter(computed) |> inner_join(fa |> filter(annual_status == "supported") |> select(unit, year, median_real_year), by = c("unit", "year")) |>
    group_by(unit, year) |> filter(n() == 4L) |> ungroup() |> mutate(seasonal_ratio = median_real / median_real_year) |>
    select(unit, era, year, quarter, source, population, period_q, seasonal_ratio)
  if (zero_amp_pse) fs$seasonal_ratio[fs$unit == "PSE"] <- 1
  mf <- fc |> filter(unit != P2_ISLAND, computed) |> select(era, period_q, dest = unit, median_real) |> expand_grid(origin = c("JFK", "MCO")) |>
    mutate(origin_id = ifelse(origin == "JFK", "12478", "13204"), dest_id = dest, source = "DB1B", population = "Pop A", records = 150L, sampled_pax = 150L,
           median_real = median_real * ifelse(origin == "JFK", 0.95, 1.05), status = "supported") |>
    select(era, period_q, origin_id, dest_id, source, population, origin, dest, records, sampled_pax, median_real, status)
  mfa <- mf |> mutate(year = as.integer(substr(period_q, 1, 4))) |> group_by(era, year, origin_id, dest_id, source, population, origin, dest) |>
    summarise(sampled_pax_year = sum(sampled_pax), median_real_year = median(median_real), .groups = "drop") |> mutate(status = "supported") |>
    select(era, year, origin_id, dest_id, source, population, origin, dest, sampled_pax_year, status, median_real_year)
  diag <- tibble(unit = UN, basket_markets = c(30L, 30L, 12L, 6L), top_market_share = c(0.2, 0.25, 0.4, 0.6), mult = c(2, 2, 3, 4))
  lk <- expand_grid(unit = UN, quarter = 1:4, y = 2011:2025) |> filter(!(y == 2025 & quarter > 2)) |>
    mutate(p1 = paste0(y - 1, "Q", quarter), p2 = paste0(y, "Q", quarter)) |>
    left_join(fc |> select(unit, period_q, m1 = median_real, ok1 = computed), by = c("unit", "p1" = "period_q")) |>
    left_join(fc |> select(unit, period_q, m2 = median_real, ok2 = computed), by = c("unit", "p2" = "period_q")) |>
    left_join(diag, by = "unit") |>
    mutate(eligible = ok1 & ok2, reason = ifelse(eligible, "", "a link cell is not supported (no estimate, Q7)"), era = "DB1B", source = "DB1B", population = "Pop A",
           c1_observed_all = ifelse(eligible, m2 / m1 - 1, NA), c2_observed_common = c1_observed_all * 0.9, c3_reweighted_common = c1_observed_all * 0.8,
           basket_pax_p1 = 400, basket_pax_p2 = 400, excluded_share_p1 = 0.1, excluded_share_p2 = 0.1,
           largest_weight_multiplier = ifelse(unit == "SJU" & y == 2016 & quarter == 1, 12, mult), weight_share_err = 0, weight_total_err = 0) |>
    mutate(across(c(basket_markets, top_market_share, basket_pax_p1, basket_pax_p2, excluded_share_p1, excluded_share_p2, largest_weight_multiplier,
                    weight_share_err, weight_total_err), ~ ifelse(eligible, .x, NA))) |>
    select(unit, quarter, p1, p2, era, source, population, eligible, reason, c1_observed_all, c2_observed_common, c3_reweighted_common, basket_markets,
           basket_pax_p1, basket_pax_p2, excluded_share_p1, excluded_share_p2, largest_weight_multiplier, top_market_share, weight_share_err, weight_total_err)
  chains <- bind_rows(lapply(UN, function(u) bind_rows(lapply(1:4, function(q) {
    yrs <- 2010:(if (q <= 2) 2025 else 2024); seg <- 0L; act <- FALSE; v <- c(100, 100, 100); ref <- NA_integer_; rows <- list()
    for (y in yrs) { cell <- fc$computed[fc$unit == u & fc$period_q == paste0(y, "Q", q)]
      if (!cell) { act <- FALSE; rows[[length(rows) + 1]] <- tibble(unit = u, quarter = q, year = y, segment = NA_integer_, reference_year = NA_integer_, link_status = "cell not supported (chain break)", index_c1 = NA_real_, index_c2 = NA_real_, index_c3 = NA_real_); next }
      l <- lk[lk$unit == u & lk$quarter == q & lk$p2 == paste0(y, "Q", q), ]
      if (act && nrow(l) == 1 && isTRUE(l$eligible)) { v <- v * (1 + c(l$c1_observed_all, l$c2_observed_common, l$c3_reweighted_common)); st <- "linked" }
      else { seg <- seg + 1L; act <- TRUE; ref <- y; v <- c(100, 100, 100); st <- if (seg == 1L) "reference (segment start)" else "new segment after a missing link" }
      rows[[length(rows) + 1]] <- tibble(unit = u, quarter = q, year = y, segment = seg, reference_year = ref, link_status = st, index_c1 = v[1], index_c2 = v[2], index_c3 = v[3]) }
    bind_rows(rows) })))) |> mutate(era = "DB1B", source = "DB1B", population = "Pop A", period_q = paste0(year, "Q", quarter)) |>
    select(unit, quarter, year, era, source, population, period_q, segment, reference_year, link_status, index_c1, index_c2, index_c3)
  ms <- c(1.2, 1.1, 1.0, 0.9, 0.85, 0.9, 1.1, 1.1, 0.85, 0.8, 0.9, 1.2); sb <- c(0, 90000, 15000, 9000); names(sb) <- UN
  mths <- ym_seq("2010-01", "2026-09")
  ap <- expand_grid(unit = UN[-1], month = mths) |> mutate(y = as.integer(substr(month, 1, 4)), m = as.integer(substr(month, 6, 7)),
    seats = round(sb[unit] * (1 + seats_g[unit] * (y - 2010)) * (1 + (ms[m] - 1) * (1 + amp_g[unit] * (y - 2010)))),
    nonstop_origins = c(SJU = 30, BQN = 5, PSE = 3)[unit])
  if (zero_amp_pse) ap$seats[ap$unit == "PSE"] <- round(sb["PSE"] * (1 + seats_g["PSE"] * (ap$y[ap$unit == "PSE"] - 2010)))
  if (ns_bqn) {                                                                                     # C3: three no-service months, annual totals and median origins unchanged
    for (yy in c(2023, 2024, 2025)) { i0 <- which(ap$unit == "BQN" & ap$month == paste0(yy, "-05")); i1 <- which(ap$unit == "BQN" & ap$month == paste0(yy, "-06"))
      ap$seats[i1] <- ap$seats[i1] + ap$seats[i0]; ap$seats[i0] <- 0; ap$nonstop_origins[i0] <- 0 }
  }
  isl <- ap |> group_by(month, y, m) |> summarise(seats = sum(seats), nonstop_origins = sum(nonstop_origins), .groups = "drop") |> mutate(unit = P2_ISLAND)
  am <- bind_rows(isl, ap) |> mutate(source = "T-100", population = "Pop B", month_status = ifelse(seats > 0, "service", "no scheduled service"),
    departures_performed = round(seats / 150), departures_scheduled = departures_performed, passengers = round(seats * 0.8),
    load_factor = ifelse(seats > 0, 0.8, NA), performed_to_scheduled = ifelse(departures_scheduled > 0, 1, NA), carriers = ifelse(seats > 0, 3L, 0L),
    carrier_top1_share = ifelse(seats > 0, 0.5, NA), carrier_hhi = ifelse(seats > 0, 0.35, NA)) |>
    select(unit, month, source, population, month_status, departures_performed, departures_scheduled, seats, passengers, load_factor, performed_to_scheduled,
           nonstop_origins, carriers, carrier_top1_share, carrier_hhi) |> arrange(unit, month)
  cs <- am |> mutate(year = as.integer(substr(month, 1, 4)), month = as.integer(substr(month, 6, 7))) |> filter(year <= 2025) |>
    group_by(unit, year) |> mutate(seasonal_ratio = if (mean(seats) > 0) seats / mean(seats) else NA_real_) |> ungroup() |> select(unit, year, month, source, population, seats, seasonal_ratio)
  routes <- am |> filter(unit == "SJU") |> transmute(origin = "JFK", dest = "SJU", month, source, population, departures_performed, departures_scheduled, seats, passengers, load_factor)
  ob <- fc |> transmute(unit, era, period_q, source, population = "Pop O", expected = TRUE, in_denominator = TRUE, fare_status = "supported", records = 200L, sampled_pax = 200L, outbound_records_retained = 200L)
  dl <- list(p1_fare_cells = fc, p1_fare_annual = fa, p1_fare_seasonality = fs, p1_market_fares = mf, p1_market_fares_annual = mfa, p1_fixed_basket_links = lk,
             p1_fixed_basket_chains = chains, p1_access_monthly = am, p1_access_routes_monthly = routes, p1_capacity_seasonality = cs, p1_outbound_readiness = ob)
  dir_create(path(dir, c("data/processed", "decisions/evidence/2026-12-12_p1_gate/build_B")))
  for (n in names(dl)) write_csv(dl[[n]], path(dir, "data/processed", paste0(n, ".csv")), na = "")
  write_csv(tibble(file = "data/processed/p1_fare_cells_db1c_restricted.csv", x = 1), path(dir, "data/processed/p1_fare_cells_db1c_restricted.csv"))  # must never be read
  fl <- path(dir, "data/processed", paste0(names(dl), ".csv"))
  write_csv(tibble(file = paste0("data/processed/", names(dl), ".csv"), dataset = names(dl), rows = vapply(fl, function(f) length(readLines(f)) - 1L, integer(1)),
                   md5 = unname(tools::md5sum(fl))), path(dir, P2_MANIFEST))
  invisible(dl)
}
integ_stub <- function(root) p2_integrity(root, path(root, P2_MANIFEST), git_ok, frz_ok)
P <- path(tmp, "proj"); dl <- mk_project(P)
hash_inputs <- function(dir) tools::md5sum(dir_ls(path(dir, "data/processed")))
h0 <- hash_inputs(P)
A <- safe(p2_stage_a(P, path(tmp, "outA"), integ_stub))
check("E01", "Stage A on the synthetic project: integrity 6/6 PASS (manifest md5 and rows checked), structural outputs written, none contains a statistic column, no outcome file",
      !A$blocking_fail && all(A$integrity$result == "PASS") && all(vapply(dir_ls(path(tmp, "outA"), glob = "*.csv"), function(f)
        !length(intersect(names(read_csv(f, n_max = 0, show_col_types = FALSE)), P2_STATISTIC_COLUMNS)), logical(1))) &&
        !file_exists(path(tmp, "outA/p2b_outcomes.csv")) && file_exists(path(tmp, "outA/p2a_q6_coverage.csv")))
me <- A$outputs$p2a_min_evidence_structural
check("E02", "Stage A structural minimum evidence: BQN chains broken in Q2-Q4 (2020 cells unsupported) -> T1b not met, T1c met; island-wide T1b met; PSE links all W2 (share 0.6) -> no usable C3 link; F3 flag for BQN 2020; 9 cut-off configurations in the coverage table",
      !me$t1b_min_ok[me$unit == "BQN"] && me$t1c_min_ok[me$unit == "BQN"] && me$t1b_min_ok[me$unit == P2_ISLAND] && me$t1c_usable_links[me$unit == "PSE"] == 0 &&
        any(A$outputs$p2a_f3_flags$unit == "BQN" & A$outputs$p2a_f3_flags$year == 2020) && length(unique(A$outputs$p2a_q6_coverage$cutoffs)) == 9)
B1 <- safe(p2_stage_b(P, path(tmp, "outB1"), integ_stub)); B2 <- safe(p2_stage_b(P, path(tmp, "outB2"), integ_stub))
asx <- B1$outputs$p2b_assessments; oc <- B1$outputs$p2b_outcomes
isl_s <- median(dl$p1_fare_cells$median_real[dl$p1_fare_cells$unit == P2_ISLAND & dl$p1_fare_cells$period_q %in% q_seq("2010Q1", "2012Q4")])
isl_e <- median(dl$p1_fare_cells$median_real[dl$p1_fare_cells$unit == P2_ISLAND & dl$p1_fare_cells$period_q %in% q_seq("2022Q3", "2025Q2")])
h1i <- asx[asx$hypothesis == "H1" & asx$unit == P2_ISLAND, ]
check("E03", "Stage B H1 island-wide (known answer): T1a change = median(end window F1) / median(start window F1) - 1 = large increase; lenses L1-L4, L6 Agree; rule-F lens from T1b Agree; Supported",
      near(h1i$change, isl_e / isl_s - 1) && h1i$band == "large" && h1i$L1 == "Agree" && h1i$L2 == "Agree" && h1i$L3 == "Agree" && h1i$L4 == "Agree" && h1i$L6 == "Agree" &&
        h1i$rule_f_source == "T1b" && h1i$rule_f == "Agree" && h1i$outcome == "Supported")
check("E04", "Stage B H1 airports: BQN uses T1c for rule F (T1b not met); PSE has no usable C3 link (W2) -> rule-F lens Unavailable -> at most Limited (here PSE fares fall: Not supported); every outcome is one of the four",
      asx$rule_f_source[asx$hypothesis == "H1" & asx$unit == "BQN"] == "T1c" && asx$rule_f[asx$hypothesis == "H1" & asx$unit == "PSE"] == "Unavailable" &&
        asx$outcome[asx$hypothesis == "H1" & asx$unit == "PSE"] == "Not supported" && all(oc$outcome %in% P2_OUTCOMES) && all(asx$outcome %in% P2_OUTCOMES))
check("E05", "C2 / Q6-5 end to end: nine provisional outcomes recorded per H1 assessment; the island-wide primary provisional outcome is Supported (no sensitivity cap inside the provisional step); SJU's one W1 link (multiplier 12) makes the alternative w1=20 differ only where it changes an outcome",
      all(lengths(strsplit(asx$provisional[asx$hypothesis == "H1"], "; ")) == 9) && grepl("^primary: Supported", h1i$provisional) && is.logical(asx$cutoff_sensitive))
check("E06", "Outcomes table: H1, H2, H3 per unit; H4 price and access; H0 per dimension and unit; rule C applied to H2/H3",
      all(c("H0", "H1", "H2", "H3", "H4") %in% oc$hypothesis) && sum(oc$hypothesis == "H4") == 2 && sum(oc$hypothesis == "H0") == 12 &&
        all(oc$rule[oc$hypothesis %in% c("H2", "H3")] == "rule C") &&
        oc$outcome[oc$hypothesis == "H2" & oc$unit == "BQN"] == p2_rule_c(asx$outcome[asx$hypothesis == "H2" & asx$unit == "BQN" & asx$measure == "T2a seats"],
                                                                         asx$outcome[asx$hypothesis == "H2" & asx$unit == "BQN" & asx$measure == "T2b nonstop origins"]))
P0 <- path(tmp, "proj_zero"); invisible(mk_project(P0, zero_amp_pse = TRUE)); Bz <- safe(p2_stage_b(P0, path(tmp, "outBz"), integ_stub))
z <- Bz$outputs$p2b_assessments
check("E07", "C1 / W-f end to end: PSE with flat capacity and flat fare seasonality -> amplitude and MRSD 0 in both windows -> 'zero to zero (unchanged by convention)', small band, Not supported (not Insufficient)",
      all(z$wf_status[z$hypothesis == "H3" & z$unit == "PSE"] == "zero to zero (unchanged by convention)") && all(z$band[z$hypothesis == "H3" & z$unit == "PSE"] == "small") &&
        all(z$outcome[z$hypothesis == "H3" & z$unit == "PSE"] == "Not supported"))
PN <- path(tmp, "proj_ns"); invisible(mk_project(PN, ns_bqn = TRUE)); BN <- safe(p2_stage_b(PN, path(tmp, "outBN"), integ_stub))
sb_ <- B1$outputs$p2b_secondary; sn <- BN$outputs$p2b_secondary; on <- BN$outputs$p2b_outcomes
check("E08", "C3 end to end: three BQN no-service months in the end window with annual seat totals and median origins unchanged -> T2a/T2b changes identical, H2 and H4 outcomes identical; T2d records the 3 months as secondary evidence only",
      sn$end_value[sn$unit == "BQN" & sn$measure == "T2d no-service months"] == 3 && sb_$end_value[sb_$unit == "BQN" & sb_$measure == "T2d no-service months"] == 0 &&
        near(BN$outputs$p2b_assessments$change[BN$outputs$p2b_assessments$hypothesis == "H2"], asx$change[asx$hypothesis == "H2"]) &&
        identical(on$outcome[on$hypothesis %in% c("H2", "H4")], oc$outcome[oc$hypothesis %in% c("H2", "H4")]))
ex <- B1$exploratory
check("E09", "Exploratory E1-E4 in separate p2x_ files, every row labelled exploratory, none in the assessments or outcomes; T1d and T3e companions written; fare outputs pass R8",
      all(vapply(ex, function(x) nrow(x) > 0 && all(x$label == P2_EXPLORATORY), logical(1))) && length(ex) == 4 && all(file_exists(path(tmp, "outB1", paste0(names(ex), ".csv")))) &&
        !any(grepl("^E[1-4]", asx$measure)) && nrow(B1$outputs$p2b_t1d) == 8 && nrow(B1$outputs$p2b_t3e_quarterly_ratios) > 0 &&
        !errs(p2_assert_r8(asx, "a")) && !errs(p2_assert_r8(B1$outputs$p2b_t1d, "t")))
check("E10", "G7 and non-interference: two stage-B runs byte-identical (manifest md5); the 11 inputs unchanged; the restricted file never read (it is not valid input and the run succeeds); nothing written under data/ or decisions/",
      p2_repro(path(tmp, "outB1"), path(tmp, "outB2"))$ok && identical(hash_inputs(P), h0) &&
        identical(sort(path_file(dir_ls(path(P, "data/processed")))), sort(c(paste0(P2_INPUTS, ".csv"), "p1_fare_cells_db1c_restricted.csv"))) &&
        length(dir_ls(path(P, "decisions"), recurse = TRUE, type = "file")) == 1)
check("E12", "Rule C end to end (H3): island-wide capacity amplitude rises (large, Supported) while fare MRSD is unchanged (small, Not supported) -> combined Limited support; H0 seasonality Not supported (capacity co-primary deteriorates)",
      asx$band[asx$hypothesis == "H3" & asx$unit == P2_ISLAND & grepl("T3a", asx$measure)] == "large" &&
        asx$outcome[asx$hypothesis == "H3" & asx$unit == P2_ISLAND & grepl("T3a", asx$measure)] == "Supported" &&
        asx$outcome[asx$hypothesis == "H3" & asx$unit == P2_ISLAND & grepl("T3b", asx$measure)] == "Not supported" &&
        oc$outcome[oc$hypothesis == "H3" & oc$unit == P2_ISLAND] == "Limited support" &&
        oc$outcome[oc$hypothesis == "H0" & oc$dimension == "seasonality" & oc$unit == P2_ISLAND] == "Not supported")
sv <- B1$outputs
check("E13", "All lenses run, none dropped (§8, G2): L6 primary and without-2020-2021 signs for every assessment; L7 with-F3 run for H1; L5 clean vs all spans; within-segment spans with S-3 roles (BQN breaks); disclosures file for G6",
      nrow(sv$p2b_sens_l6_l7[sv$p2b_sens_l6_l7$lens == "L6 trend sign", ]) == 2 * nrow(asx) && sum(sv$p2b_sens_l6_l7$lens == "L7 F3 years") == 4 &&
        nrow(sv$p2b_sens_l5_spans) == 8 && any(sv$p2b_segment_spans$unit == "BQN" & sv$p2b_segment_spans$segment == 2) &&
        all(c("K2", "F3", "A5", "NS", "AIRLINES") %in% sv$p2b_disclosures$id) && file_exists(path(tmp, "outB1/p2b_disclosures.csv")))
e2 <- B1$exploratory$p2x_e2_shock_recovery; fcd <- dl$p1_fare_cells
fr <- function(u, p) fcd$median_real[fcd$unit == u & fcd$period_q == p]
check("E14", "I-9 / §10 E2: shock-recovery paths include quarterly DB1B fares (Maria 2017Q3-2019Q4 vs the same quarter of 2016; COVID 2020Q1-2023Q4 vs 2019) as well as monthly capacity; known answers; labelled exploratory; no fare after 2025Q2; T1c counts (positive, negative, zero) in p2b_fixed_basket",
      all(c("seats (monthly, T-100)", "F1 median real fare (quarterly, DB1B)") %in% e2$measure) &&
        near(e2$ratio_to_base[e2$unit == P2_ISLAND & e2$period == "2018Q1" & grepl("fare", e2$measure)], fr(P2_ISLAND, "2018Q1") / fr(P2_ISLAND, "2016Q1")) &&
        near(e2$ratio_to_base[e2$unit == "SJU" & e2$period == "2021Q3" & grepl("fare", e2$measure)], fr("SJU", "2021Q3") / fr("SJU", "2019Q3")) &&
        sum(grepl("fare", e2$measure) & e2$unit == P2_ISLAND) == 10 + 16 && all(e2$label == P2_EXPLORATORY) &&
        all(c("t1c_positive", "t1c_negative", "t1c_zero") %in% names(B1$outputs$p2b_fixed_basket)) && !"t1c_share_positive" %in% names(B1$outputs$p2b_fixed_basket) &&
        with(B1$outputs$p2b_fixed_basket, all(t1c_positive + t1c_negative + t1c_zero == t1c_links)))
Pbad <- path(tmp, "proj_bad"); invisible(mk_project(Pbad)); write_csv(tibble(x = 1), path(Pbad, "data/processed/p1_access_monthly.csv"))
Ab <- safe(p2_stage_a(Pbad, path(tmp, "outAbad"), integ_stub)); Bb <- safe(p2_stage_b(Pbad, path(tmp, "outBbad"), integ_stub))
check("E11", "Fail-closed: an input that no longer matches the manifest -> I4 FAIL; stage A and stage B stop after writing only their integrity file",
      Ab$blocking_fail && Bb$blocking_fail && identical(path_file(dir_ls(path(tmp, "outAbad"))), "p2a_integrity.csv") && identical(path_file(dir_ls(path(tmp, "outBbad"))), "p2b_integrity.csv"))

# =============================================================== report
res <- bind_rows(results)
print(as.data.frame(res[, c("id", "result")]), right = FALSE)
for (i in which(res$result != "PASS")) cat("\nFAIL", res$id[i], ":", res$scenario[i], "\n  ", res$detail[i], "\n")
if (!nzchar(Sys.getenv("PGH_P2_SRC"))) { dir_create(path(ROOT, "tests/phase2")); write_csv(res, path(ROOT, "tests/phase2/last_p2_results.csv")) }  # mutation runs do not overwrite
cat(sprintf("\nPhase 2 tests: %d/%d PASS\n", sum(res$result == "PASS"), nrow(res)))
if (any(res$result != "PASS")) quit(status = 1)
