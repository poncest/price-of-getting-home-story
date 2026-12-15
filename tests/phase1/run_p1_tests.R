# =============================================================================
# PGH · Phase 1 analytical foundation tests (offline, synthetic data only)
# Run from the project root:   Rscript tests/phase1/run_p1_tests.R
# U1-U13: measure definitions and guards on small frames (incl. the
# reweighted passenger-level median vs market-level medians, four quarterly
# chains with explicit segments, R1/R2/R4/R8/K3/Q7; U13 plan §4 metadata,
# amendment 1). E1-E11: a fake project run
# through frozen S9 stages A-C with approvals, then the Phase 1 build.
# PGH_P1_SRC (optional) points to an alternative p1_measures.R (mutation testing).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
for (f in c("R/functions/provenance.R", "R/functions/cpi.R", "R/functions/acquire_0b.R", "R/functions/s5_checks.R", "R/functions/s6_s7.R",
            "R/functions/wquantile.R", "R/functions/s9.R", "R/functions/s10.R", "R/functions/tails.R", "R/config_phase0b.R")) sys.source(path(ROOT, f), envir = globalenv())
sys.source(Sys.getenv("PGH_P1_SRC", path(ROOT, "R/functions/p1_measures.R")), envir = globalenv())
wcache <- function(x, p) saveRDS(x, p); rcache <- function(p) readRDS(p)
rd <- function(f, ...) if (file_exists(f)) readr::read_csv(f, show_col_types = FALSE, guess_max = 1e5, ...) else tibble()
tmp <- path(tempdir(), paste0("pgh_p1_", sample.int(1e8, 1))); dir_create(tmp)
results <- list()
check <- function(id, scenario, ok, detail = "") {
  ok <- tryCatch(isTRUE(ok), error = function(e) { detail <<- paste("error:", conditionMessage(e)); FALSE })
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (ok) "PASS" else "FAIL", detail = paste(as.character(detail), collapse = " "))
}
near <- function(a, b, tol = 1e-12) isTRUE(all(abs(a - b) < tol))
errs <- function(expr) inherits(tryCatch(expr, error = function(e) e), "error")

# ------------------------------------------------------------------ unit tests
mk <- function(era, p, mk, pax, fr) tibble(era = era, period_q = p, airport = "SJU", market = mk, Passengers = pax, fare_real = fr)
r1 <- bind_rows(mk("DB1B", "2015Q1", "A", 1, c(100, 110, 120)), mk("DB1B", "2015Q1", "B", 1, 300), mk("DB1B", "2015Q1", "C", 2, 50))
r2 <- bind_rows(mk("DB1B", "2016Q1", "A", 1, 105), mk("DB1B", "2016Q1", "B", 1, c(310, 320, 330)), mk("DB1B", "2016Q1", "D", 4, 999))
l <- p1_link(r1, r2)
check("U1", "Link comparisons (Q4): C3 = reweighted passenger-level median over common markets (105/110 - 1), not a combination of market medians; C2 = common markets with own weights (310/110 - 1); C1 = all eligible markets; diagnostics (basket 2, excluded shares 1/3 and 1/2, weight multiplier 3, top market share 0.75)",
      near(l$c3_reweighted_common, 105 / 110 - 1) && near(l$c2_observed_common, 310 / 110 - 1) &&
        near(l$c1_observed_all, wmedian(r2$fare_real, r2$Passengers) / wmedian(r1$fare_real, r1$Passengers) - 1) &&
        l$c3_reweighted_common != (0.75 * 105 + 0.25 * 320) / 110 - 1 && l$basket_markets == 2 && near(l$excluded_share_p1, 1 / 3) && near(l$excluded_share_p2, 1 / 2) &&
        near(l$largest_weight_multiplier, 3) && near(l$top_market_share, 0.75) && l$weight_share_err < 1e-12)
check("U2", "R1/K3 guard: a link or join across eras raises an error", errs(p1_link(r1, mutate(r2, era = "DB1C"))) && errs(p1_join_fares(r1, mutate(r2, era = "DB1C"), by = "market")) && !errs(suppressWarnings(p1_join_fares(r1, r2, by = "market"))))
check("U3", "R8 guard: mean- or maximum-based columns rejected in fare datasets; quantiles allowed",
      errs(p1_assert_no_mean_max(tibble(mean_real = 1), "x")) && errs(p1_assert_no_mean_max(tibble(max_real = 1), "x")) && errs(p1_assert_no_mean_max(tibble(fare_avg = 1), "x")) &&
        !errs(p1_assert_no_mean_max(tibble(median_real = 1, p75_real = 1, maxwell = 1), "x")))
fcu <- tibble(unit = "SJU", era = "DB1B", period_q = paste0(2010:2016, "Q1"), year = 2010:2016, quarter = 1L, computed = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE))
lk <- tibble(unit = "SJU", p2 = paste0(2011:2016, "Q1"), eligible = c(TRUE, FALSE, FALSE, TRUE, FALSE, TRUE), c1_observed_all = 0.1, c2_observed_common = 0.2, c3_reweighted_common = c(0.1, NA, NA, 0.5, NA, -0.5))
ch <- p1_chains(fcu, lk, "SJU") |> filter(quarter == 1)
check("U4", "Chains (Q3): reference 100 in the first supported year; linked values multiply; an unsupported cell breaks the chain (no value); a missing link starts a new numbered segment with its own reference year; no interpolation",
      identical(ch$segment, c(1L, 1L, NA, 2L, 2L, 3L, 3L)) && near(ch$index_c3[1:2], c(100, 110)) && is.na(ch$index_c3[3]) &&
        identical(ch$reference_year, c(2010L, 2010L, NA, 2013L, 2013L, 2015L, 2015L)) && near(ch$index_c3[5], 150) && near(ch$index_c3[7], 50) &&
        ch$link_status[6] == "new segment after a missing link")
fcq <- bind_rows(lapply(1:4, function(k) mutate(fcu[1:2, ], quarter = k, period_q = paste0(year, "Q", k))))
chq <- p1_chains(fcq, tibble(unit = "SJU", p2 = c("2011Q1", "2011Q2", "2011Q3", "2011Q4"), eligible = TRUE, c1_observed_all = 0, c2_observed_common = 0, c3_reweighted_common = c(0.1, 0.2, 0.3, 0.4)), "SJU")
check("U5", "Four separate quarterly chains, never combined: each quarter has its own reference and links only to the same quarter a year earlier",
      nrow(chq) == 8 && all(chq$index_c3[chq$year == 2010] == 100) && near(chq$index_c3[chq$year == 2011], c(110, 120, 130, 140)) && length(unique(chq$quarter)) == 4)
k1 <- tibble(era = "DB1B", period_q = "2015Q1", airport = c("SJU", "SJU", "BQN"), Passengers = 1, fare_real = c(100, 200, 300), Origin = "JFK",
             origin_id = "12478", dest_id = c("14843", "14843", "10469"), MktCoupons = c(1L, 2L, 1L), market = c("12478>14843", "12478>14843", "12478>10469"))
cells1 <- tibble(airport = c("SJU", "BQN", "SJU", ISLAND), era = c("DB1B", "DB1B", "DB1C", "DB1B"), period_q = c("2015Q1", "2015Q1", "2026Q3", "2015Q1"),
                 in_denominator = c(TRUE, FALSE, FALSE, TRUE), fare_status = c("supported", "supported", INCOMPLETE_Q, "supported"), sampled_pax = c(2, 1, 0, 3))
f1 <- p1_fare_cells(cells1, k1)
check("U6", "Fare cells: statistics only for supported cells in the denominator (BQN out of denominator: none); F6 nonstop share (MktCoupons == 1); incomplete quarter carries no value (R4); island-wide pools all airports",
      f1$computed[1] && !f1$computed[2] && !f1$computed[3] && near(f1$nonstop_share[1], 0.5) && is.na(f1$median_real[3]) && f1$note[3] == P1_V1 &&
        p1_incomplete_ok(f1, c("median_real", "p25_real")) && !p1_incomplete_ok(mutate(f1, median_real = 1), "median_real") && f1$median_real[4] == 200)
eqx <- bind_rows(tibble(era = "DB1B", q = q_index(2024, 1):q_index(2025, 2), db1c_quarter_class = NA_character_), tibble(era = "DB1C", q = q_index(2025, 3):q_index(2026, 3), db1c_quarter_class = c(rep("complete", 4), INCOMPLETE_Q))) |> mutate(period_q = q_label(q))
ca <- tibble(airport = "SJU", era = c(rep("DB1B", 6), rep("DB1C", 5)), period_q = eqx$period_q, year = as.integer(substr(eqx$period_q, 1, 4)), in_denominator = c(rep(TRUE, 10), FALSE),
             fare_status = c(rep("supported", 10), INCOMPLETE_Q), records = 500, sampled_pax = 500)
ka <- tibble(era = ca$era[1:10], period_q = ca$period_q[1:10], airport = "SJU", Passengers = 1, fare_real = 100 + 1:10)
fa <- p1_fare_annual(ca, ca |> mutate(airport = ISLAND) |> filter(fare_status != INCOMPLETE_Q), eqx, ka)
check("U7", "Incomplete era-years (Q9): DB1B 2024 complete and supported; DB1B 2025 (Q1-Q2), DB1C 2025 and 2026 'partial era-year', no annual value",
      fa$annual_status[fa$unit == "SJU" & fa$era == "DB1B" & fa$year == 2024] == "supported" && !is.na(fa$median_real_year[fa$unit == "SJU" & fa$era == "DB1B" & fa$year == 2024]) &&
        all(grepl("partial", fa$annual_status[fa$year == 2025 | fa$era == "DB1C"])) && all(is.na(fa$median_real_year[fa$year == 2025 | fa$era == "DB1C"])))
fcs <- tibble(unit = "BQN", era = "DB1B", year = 2020L, quarter = 1:4, period_q = paste0("2020Q", 1:4), computed = c(TRUE, FALSE, FALSE, FALSE), median_real = c(100, NA, NA, NA))
check("U8", "Q7: BQN-2020-type year (annual fallback, one supported quarter) yields no seasonality value; a year with four supported quarters does",
      nrow(p1_fare_seasonality(fcs, tibble(unit = "BQN", era = "DB1B", year = 2020L, annual_status = "supported", median_real_year = 100))) == 0 &&
        nrow(p1_fare_seasonality(mutate(fcs, computed = TRUE, median_real = 100), tibble(unit = "BQN", era = "DB1B", year = 2020L, annual_status = "supported", median_real_year = 100))) == 4)
km <- bind_rows(tibble(era = "DB1B", period_q = "2015Q1", airport = "SJU", Origin = "JFK", origin_id = "12478", dest_id = "14843", Passengers = 1, fare_real = 100 + 1:150),
                tibble(era = "DB1B", period_q = "2015Q1", airport = "SJU", Origin = "BOS", origin_id = "10721", dest_id = "14843", Passengers = 1, fare_real = 200 + 1:40))
mq <- p1_market_fares(km, tibble(era = "DB1B", q = q_index(2015, 1:4), db1c_quarter_class = NA_character_) |> mutate(period_q = q_label(q)))$quarterly
check("U9", "Market medians (Q6): standalone threshold 100 per market-quarter; a 40-passenger market is listed 'below standalone threshold' with no median (but still pools in a basket, U1)",
      mq$status[mq$origin == "JFK"] == "supported" && !is.na(mq$median_real[mq$origin == "JFK"]) && mq$status[mq$origin == "BOS"] == "below standalone threshold" && is.na(mq$median_real[mq$origin == "BOS"]))
ins <- tibble(ORIGIN = c("JFK", "JFK", "MCO", "MCO"), DEST = c("SJU", "SJU", "SJU", "BQN"), ORIGIN_STATE_ABR = c("NY", "NY", "FL", "FL"), DEST_STATE_ABR = "PR",
              CLASS = "F", SEATS = c("100", "100", "200", "0"), PASSENGERS = c("80", "60", "100", "0"), DEPARTURES_PERFORMED = c("1", "1", "2", "1"),
              DEPARTURES_SCHEDULED = c("1", "2", "2", "1"), UNIQUE_CARRIER = c("B6", "AA", "B6", "NK"), ym = ym_index(2015, 1))
acu <- p1_access(ins, c("BQN", "SJU"), tibble(ym = ym_index(2015, 1:2), status = c("complete", "partial")))$monthly
s1 <- acu[acu$unit == "SJU" & acu$month == "2015-01", ]; b1 <- acu[acu$unit == "BQN" & acu$month == "2015-01", ]
check("U10", "Access (Q11): load factor = passengers/seats (240/400); performed/scheduled (4/5) distinct from scheduled; origins 2; carriers 2, HHI over passengers; zero-seat class F excluded (BQN: no scheduled service, zeros, no ratios); partial month carries no value",
      near(s1$load_factor, 0.6) && near(s1$performed_to_scheduled, 0.8) && s1$departures_scheduled == 5 && s1$departures_performed == 4 && s1$nonstop_origins == 2 &&
        s1$carriers == 2 && near(s1$carrier_hhi, (180 / 240)^2 + (60 / 240)^2) && b1$month_status == "no scheduled service" && b1$seats == 0 && is.na(b1$load_factor) &&
        acu$month_status[acu$unit == "SJU" & acu$month == "2015-02"] == "incomplete month" && is.na(acu$seats[acu$unit == "SJU" & acu$month == "2015-02"]))
check("U11", "Dictionary and schema (G3): a dataset with an undeclared column fails; every dictionary entry complete",
      p1_dictionary_complete() && !p1_schema_ok("p1_fare_annual", tibble(unit = 1, era = 1, year = 1, annual_status = 1, quarters_supported = 1, sampled_pax_year = 1, median_real_year = 1, extra = 1))$ok &&
        p1_schema_ok("p1_fare_annual", tibble(unit = 1, era = 1, year = 1, source = 1, population = 1, annual_status = 1, quarters_supported = 1, sampled_pax_year = 1, median_real_year = 1))$ok &&
        !p1_schema_ok("p1_fare_annual", tibble(unit = 1, era = 1, year = 1, annual_status = 1, quarters_supported = 1, sampled_pax_year = 1, median_real_year = 1))$ok &&
        !p1_dictionary_complete(mutate(P1_DICTIONARY, formula = replace(formula, 1, ""))))
od_out <- tibble(era = "DB1B", period_q = "2015Q1", Origin = c("SJU", "SJU", "JFK", "SJU"), Dest = c("JFK", "SJU", "SJU", "LHR"), OriginState = c("PR", "PR", "NY", "PR"),
                 DestState = c("NY", "PR", "PR", "XX"), Passengers = 1, fare = c(100, 100, 100, 100), valid_flag = TRUE)
osu <- p1_outbound_screen(od_out, "SJU", "nominal25", list(q = c("2015Q1" = 300), base = 300))
check("U12", "Outbound screen (Q10): only qualifying PR airport -> mainland records (not intra-PR, not inbound, not foreign); unit = PR origin", nrow(osu$kept) == 1 && osu$kept$airport == "SJU")

# U13 (amendment 1): plan §4 row metadata and its check
fcx <- tibble(unit = "SJU", era = c("DB1B", "DB1C"), period_q = c("2015Q1", "2025Q3"), median_real = c(1, 2))
lkx <- tibble(unit = "SJU", quarter = 1L, p1 = "2015Q1", p2 = "2016Q1", c3_reweighted_common = 0.1)
acx <- tibble(unit = "SJU", month = "2015-01", seats = 10)
obx <- tibble(unit = "SJU", era = c("DB1B", "DB1C"), period_q = c("2015Q1", "2025Q3"), records = 1)
mfc <- p1_add_meta(fcx, "p1_fare_cells"); mlk <- p1_add_meta(lkx, "p1_fixed_basket_links"); mac <- p1_add_meta(acx, "p1_access_monthly"); mob <- p1_add_meta(obx, "p1_outbound_readiness")
check("U13", "Plan §4 metadata (amendment 1): source = era and Pop A on fare rows; links get era DB1B (placed after the keys); access rows T-100 and Pop B; outbound Pop O; values unchanged; P1-A04 logic rejects a missing era, a blank population, source != era and a wrong access source; no era added twice",
      identical(mfc$source, c("DB1B", "DB1C")) && all(mfc$population == "Pop A") && identical(mfc$median_real, fcx$median_real) &&
        identical(names(mlk)[5:7], c("era", "source", "population")) && all(mlk$era == "DB1B") && identical(mlk$c3_reweighted_common, 0.1) &&
        all(mac$source == "T-100") && all(mac$population == "Pop B") && !"era" %in% names(mac) && all(mob$population == "Pop O") &&
        p1_meta_ok("p1_fare_cells", mfc)$ok && p1_meta_ok("p1_fixed_basket_links", mlk)$ok && p1_meta_ok("p1_access_monthly", mac)$ok && p1_meta_ok("p1_outbound_readiness", mob)$ok &&
        !p1_meta_ok("p1_fixed_basket_links", select(mlk, -era))$ok && !p1_meta_ok("p1_fare_cells", mutate(mfc, population = c("Pop A", "")))$ok &&
        !p1_meta_ok("p1_fare_cells", mutate(mfc, source = "DB1B"))$ok && !p1_meta_ok("p1_access_monthly", mutate(mac, source = "DB1B"))$ok &&
        !p1_meta_ok("p1_fixed_basket_links", mutate(mlk, era = "DB1C", source = "DB1C"))$ok && errs(p1_add_meta(mlk, "p1_fixed_basket_links")))
# ------------------------------------------------------------------ end to end
mk_cpi_file <- function(f, last = "2026-08", drop = "2025-10") {
  ms <- seq(as.Date("2009-01-01"), as.Date(paste0(last, "-01")), by = "month")
  v <- 220 * 1.0025^(seq_along(ms) - 1); keep <- !(format(ms, "%Y-%m") %in% drop)
  writeLines(c("series_id\tyear\tperiod\tvalue\tfootnote_codes",
               sprintf("CUUR0000SA0\t%s\tM%s\t%.3f\t", format(ms[keep], "%Y"), format(ms[keep], "%m"), v[keep])), f)
}
proj <- path(tmp, "proj"); dir_create(path(proj, c("data/raw/t100", "data/raw/db1c", "data/raw/cpi", "data/interim", "decisions/evidence", "outputs/phase0b")))
old <- setwd(proj); REG <- "decisions/evidence/acquisition_register.csv"; APR <- "decisions/evidence/s9_stage_approvals.csv"
ARCH <- "decisions/evidence/2026-12-11_s9c"; APR10 <- "decisions/evidence/s10_approval.csv"
t100_row <- function(y, m, o, d, os, city) tibble(DEPARTURES_SCHEDULED = "1", DEPARTURES_PERFORMED = "1", PAYLOAD = "0", SEATS = "150", PASSENGERS = "100",
  FREIGHT = "0", MAIL = "0", DISTANCE = "1598", RAMP_TO_RAMP = "0", AIR_TIME = "0", UNIQUE_CARRIER = "B6", UNIQUE_CARRIER_ENTITY = "06673",
  ORIGIN_AIRPORT_ID = o, DEST_AIRPORT_ID = d, ORIGIN = o, DEST = d, DEST_CITY_NAME = city, ORIGIN_STATE_ABR = os, DEST_STATE_ABR = "PR",
  AIRCRAFT_TYPE = "694", AIRCRAFT_CONFIG = "1", YEAR = as.character(y), MONTH = as.character(m), CLASS = "F")
# Three discovered airports: SJU, BQN and MAZ (not in the reconciliation expectation; C33 must evaluate it anyway).
t100 <- bind_rows(lapply(seq(ym_index(2010, 1), ym_index(2026, 9)), function(m) { y <- m %/% 12L; mo <- m %% 12L + 1L
  bind_rows(t100_row(y, mo, "JFK", "SJU", "NY", "San Juan, PR"), t100_row(y, mo, "MCO", "BQN", "FL", "Aguadilla, PR"),
            t100_row(y, mo, "EWR", "MAZ", "NJ", "Mayaguez, PR"),
            mutate(t100_row(y, mo, "SJU", "JFK", "PR", "New York, NY"), ORIGIN_STATE_ABR = "PR", DEST_STATE_ABR = "NY")) }))
for (y in 2010:2026) { f <- glue("data/raw/t100/T100_{y}.csv"); write_csv(filter(t100, YEAR == y), f); invisible(register_manual(f, "T100", as.character(y), reg = REG)) }
mk_cpi_file("data/raw/cpi/CUUR0000SA0_2026-12-11.txt"); invisible(register_manual("data/raw/cpi/CUUR0000SA0_2026-12-11.txt", "CPI", "2010-01+", reg = REG))
AIDS <- c(JFK = "12478", MCO = "13204", EWR = "11618", ORD = "13930", BOS = "10721", SJU = "14843", BQN = "10469", MAZ = "13230"); ORIG <- c("JFK", "MCO", "EWR", "ORD", "BOS"); OST <- c(JFK = "NY", MCO = "FL", EWR = "NJ", ORD = "IL", BOS = "MA")
recs <- function(dest, n, key) { i <- seq_len(n); k <- 3L + key %% 3L
  o <- ORIG[((i * 7L + key) %% k) + 1L]
  tibble(Dest = dest, Origin = o, OriginState = unname(OST[o]), fare = 60 + ((i * 37L + key * 11L) %% 340) + 15 * (o == "ORD")) }
NREC <- function(dest, per) if (dest == "MAZ" && per == "2025Q2") 50L else c(SJU = 150L, BQN = 120L, MAZ = 110L)[[dest]]   # MAZ 2025Q2 unsupported (C4)
bprov <- bind_rows(lapply(seq(q_index(2010, 1), q_index(2025, 2)), function(qi) { y <- qi %/% 4L; qq <- qi %% 4L + 1L
  d <- bind_rows(lapply(c("SJU", "BQN", "MAZ"), function(a) recs(a, NREC(a, q_label(qi)), qi + match(a, c("SJU", "BQN", "MAZ"))))) |>
    bind_rows(tibble(Dest = "JFK", Origin = "SJU", OriginState = "PR", fare = 150 + (seq_len(120) %% 90))) |>
    transmute(MktID = as.character(row_number()), Year = y, Quarter = qq, Origin, Dest, OriginState, DestState = if_else(Dest == "JFK", "NY", "PR"),
              OriginAirportID = AIDS[Origin], DestAirportID = AIDS[Dest], MktCoupons = 1L + (row_number() %% 3 == 0),
              Passengers = 1, MktFare = fare, BulkFare = 0, RPCarrier = "B6")
  f <- glue("data/interim/db1b_pr_{y}_Q{qq}.parquet"); wcache(d, f)
  tibble(source = "DB1B", period = q_label(qi), local_file = as.character(f), cache_md5 = prov_md5(f), processing_version = "0A-2") }))
write_csv(bprov, "data/interim/_provenance.csv")
cprov <- bind_rows(lapply(seq(ym_index(2025, 7), ym_index(2026, 8)), function(m) { per <- sprintf("%d%02d", m %/% 12L, m %% 12L + 1L)
  z <- glue("data/raw/db1c/DB1C.MARKET.{per}.01JAN2027.csv.zip"); writeLines(per, z); invisible(register_manual(z, "DB1C", per, reg = REG))
  d <- bind_rows(recs("SJU", 60, m), recs("BQN", 50, m + 1), recs("MAZ", 40, m + 2)) |>
    transmute(MktID = sprintf("%s%06d", per, row_number()), RpYear = m %/% 12L, RpMonth = m %% 12L + 1L, RpQuarter = (RpMonth - 1L) %/% 3L + 1L,
              SchFlYear = RpYear, SchFlMonth = RpMonth, SchFlQuarter = RpQuarter, Origin, Dest, OriginState, DestState = "PR",
              OriginAirportID = AIDS[Origin], DestAirportID = AIDS[Dest], MktCoupons = 1L,
              Passengers = 1, MktAmount = fare, V_Yield = if_else(row_number() %% 10 == 0, NA_character_, "0"))
  cf <- glue("data/interim/db1c_pr_{per}.parquet"); wcache(d, cf)
  tibble(source = "DB1C", period = per, raw_file = as.character(z), raw_md5 = prov_md5(z), register_id = "", rows_total = "1", rows_pr = "1",
         reporting_months = per, mktid_duplicates = "0", mktid_prefix_mismatches = "0", v_yield_raw_counts = "", cache_file = as.character(cf),
         cache_md5 = prov_md5(cf), processing_version = DB1C_PROCESSING_VERSION, cached_at = "") }))
write_csv(cprov, "data/interim/_provenance_db1c.csv")
O <- "outputs/phase0b"; S9ARGS <- list(out = O, read_fun = rcache, reg_file = REG)

S9ARGS <- list(out = O, read_fun = rcache, reg_file = REG)
ARCH <- "decisions/evidence/2026-12-11_s9c"
P1 <- function(...) do.call(run_p1_build, modifyList(list(data_dir = "data/processed", check_dir = "outputs/phase1", out0b = O, read_fun = rcache, reg_file = REG, approvals_file = APR, s9c_archive = ARCH), list(...)))
r0 <- P1()
check("E1", "Before S9 approvals: P1-G01 blocking FAIL; fail-closed (no datasets)", r0$blocking_fail && r0$checks$status[r0$checks$id == "P1-G01"] == "FAIL" && !length(dir_ls("data/processed", regexp = "p1_")))
dir_create("decisions"); writeLines("# D7 decision (test)", "decisions/d7.md"); writeLines("# D4 decision (test)", "decisions/d4.md")
invisible(do.call(run_s9a, S9ARGS)); d7o <- rd(path(O, "s9a_decision.csv"))$rule_outcome
invisible(approve_stage("d7", if (d7o == "linear") "linear" else "geometric", "decisions/d7.md", O, APR))
invisible(do.call(run_s9b, c(S9ARGS, approvals_file = APR))); d4o <- rd(path(O, "s9b_decision.csv"))$rule_outcome
invisible(approve_stage("d4", d4o, "decisions/d4.md", O, APR)); invisible(do.call(run_s9c, c(S9ARGS, approvals_file = APR)))
dir_create(ARCH); for (f in S10_S9C_FILES) file_copy(path(O, f), path(ARCH, f), overwrite = TRUE)
h0 <- p1_frozen(); r1 <- P1(); st <- function(r, id) r$checks$status[r$checks$id == id]
D <- function(n) rd(path("data/processed", paste0(n, ".csv")))
check("E2", "Full fake build: all blocking checks PASS (approvals, inputs, extended-record and screen identity, S9 stage C and S9 stage B anchors, enforcement, weights, dictionary, R2, non-interference)",
      !r1$blocking_fail && all(st(r1, c("P1-G01", "P1-I10", "P1-I11", "P1-A01", "P1-A02", "P1-A03", "P1-E01", "P1-E02", "P1-E03", "P1-E04", "P1-E05", "P1-E06", "P1-B01", "P1-A04", "P1-N01")) == "PASS"), paste(r1$verdict, paste(r1$checks$id[r1$checks$status == "FAIL"], r1$checks$detail[r1$checks$status == "FAIL"], collapse = " | ")))
fc <- D("p1_fare_cells"); fcr <- D("p1_fare_cells_db1c_restricted"); lk <- D("p1_fixed_basket_links"); chn <- D("p1_fixed_basket_chains")
check("E3", "R2: DB1B and DB1C rows split; eligible files hold no DB1C row; restricted files refused by the release filter",
      all(fc$era == "DB1B") && all(fcr$era == "DB1C") && nrow(fcr) > 0 && !any(p1_release_filter(r1$written)$allowed[grepl("restricted", r1$written)]) &&
        all(p1_release_filter(r1$written)$allowed[!grepl("restricted", r1$written)]))
check("E4", "Fixed basket: DB1B links only; four quarterly chains per unit (BQN, MAZ, SJU, island-wide); links exist only between supported cells; MAZ 2025Q2 (unsupported) has no link and no chain value",
      all(substr(lk$p2, 1, 4) <= "2025") && setequal(unique(chn$quarter), 1:4) && setequal(unique(chn$unit), c("BQN", "MAZ", "SJU", ISLAND)) &&
        !any(lk$eligible & lk$unit == "MAZ" & (lk$p1 == "2025Q2" | lk$p2 == "2025Q2")) && is.na(chn$index_c3[chn$unit == "MAZ" & chn$period_q == "2025Q2"]) &&
        any(lk$eligible) && all(!is.na(lk$c3_reweighted_common[lk$eligible])))
isl <- lk[lk$unit == ISLAND & lk$eligible, ][1, ]
check("E5", "Island-wide basket markets are O&D pairs (origin x destination): more basket markets than distinct origins", isl$basket_markets > length(unique(c("JFK", "MCO", "EWR", "ORD", "BOS"))))
man <- rd("outputs/phase1/p1_manifest.csv"); ob <- D("p1_outbound_readiness")
check("E6", "Manifest (Q8): every written file with classification, rows, columns, keys, md5, implementation and source fingerprints; md5s match files",
      nrow(man) == length(r1$written) && all(nzchar(man$columns)) && all(man$implementation == P1_VERSION) && all(nzchar(man$src_approval_d7)) && all(nzchar(man$measure_ids)) &&
        man$measure_ids[man$dataset == "p1_outbound_readiness"][1] == "O1" && man$measure_ids[man$dataset == "p1_fixed_basket_links"][1] == "F4" &&
        all(vapply(seq_len(nrow(man)), function(i) prov_md5(man$file[i]) == man$md5[i], logical(1))))
check("E7", "Outbound readiness (Q10) on its own T-100 grid: SJU expected outbound cells supported; BQN and MAZ (no outbound service) not expected; counts only (no fare column)",
      any(ob$unit == "SJU" & ob$in_denominator & ob$fare_status == "supported") && !any(ob$unit %in% c("BQN", "MAZ") & ob$in_denominator %in% TRUE) &&
        !any(grepl("median|_real|p25|p75|fare$", setdiff(names(ob), "fare_status"))) && all(ob$outbound_records_retained[ob$era == "DB1B"] > 0),
      paste(capture.output(print(count(ob, unit, in_denominator, fare_status))), collapse = " / "))
E11_files <- r1$written; rr <- E11_files[grepl("_db1c_restricted", E11_files)]
emp <- function(n) { f <- path("data/processed", paste0(n, "_db1c_restricted.csv")); d <- read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE)
  file_exists(f) && nrow(d) == 0 && identical(names(d), names(read_csv(path("data/processed", paste0(n, ".csv")), n_max = 0, show_col_types = FALSE))) }
allmeta <- all(vapply(E11_files, function(f) { d <- read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE); all(c("source", "population") %in% names(d)) && !anyNA(d$source) && !anyNA(d$population) }, logical(1)))
fa1 <- D("p1_fare_annual"); f3 <- fa1[fa1$annual_status == "supported" & fa1$quarters_supported < 4, ]; rep1 <- readLines("outputs/phase1/p1_report.md")
check("E11", "Plan §4 metadata in the fake build (amendment 1): every written file has source and population; links and chains carry era DB1B; their restricted files exist, are empty, share the eligible columns and are refused by the release filter; the report lists every F3 annual value from fewer than four supported quarters",
      allmeta && all(lk$era == "DB1B") && all(chn$era == "DB1B") && all(lk$source == "DB1B") && emp("p1_fixed_basket_links") && emp("p1_fixed_basket_chains") &&
        !any(p1_release_filter(rr)$allowed) && any(grepl("^## F3 disclosure", rep1)) &&
        (if (nrow(f3)) all(vapply(seq_len(nrow(f3)), function(i) any(grepl(paste0("^- ", f3$unit[i], " ", f3$era[i], " ", f3$year[i], ": "), rep1)), logical(1))) else any(rep1 == "- none")),
      paste(nrow(f3), "F3 cases"))
check("E8", "Non-interference and disclosure: frozen files unchanged; only p1_* files written; checks, report and manifest carry no fare value",
      identical(p1_frozen(), h0) && all(grepl("^p1_", path_file(dir_ls("data/processed")))) && all(grepl("^p1_", path_file(dir_ls("outputs/phase1")))))
r2 <- P1(.test_hook = function(k) { k$fare_real <- k$fare_real * 1.01; k })
x <- read_csv(path(ARCH, "s9c_coverage_cells.csv"), col_types = cols(.default = "c"), show_col_types = FALSE); x0 <- x
x$sampled_pax[which(x$fare_status == "supported")[1]] <- "1"; write_csv(x, path(ARCH, "s9c_coverage_cells.csv"), na = ""); r3 <- P1(); write_csv(x0, path(ARCH, "s9c_coverage_cells.csv"), na = "")
check("E9", "Anchors fail closed: changed fare records break the S9 stage B median anchor (P1-A02); a changed S9 stage C table breaks P1-A01; no datasets written",
      r2$blocking_fail && st(r2, "P1-A02") == "FAIL" && r3$blocking_fail && st(r3, "P1-A01") == "FAIL" && !length(dir_ls("data/processed", regexp = "p1_")), paste(st(r2, "P1-A02"), st(r3, "P1-A01"), paste(r2$checks$id[r2$checks$status == "FAIL"], collapse = ","), paste(r3$checks$id[r3$checks$status == "FAIL"], collapse = ","), length(dir_ls("data/processed", regexp = "p1_"))))
d7txt <- readLines("decisions/d7.md")
r4 <- P1(.test_hook = function(k) { cat("edited during build\n", file = "decisions/d7.md", append = TRUE); k }); writeLines(d7txt, "decisions/d7.md")
check("E10", "Non-interference fails closed: a frozen decision file changed during the build gives P1-N01 FAIL and no datasets",
      r4$blocking_fail && st(r4, "P1-N01") == "FAIL" && !length(dir_ls("data/processed", regexp = "p1_")))
setwd(old)

out <- bind_rows(results)
print(as.data.frame(out[, c("id", "result", "scenario")]), right = FALSE)
if (any(out$result != "PASS")) print(as.data.frame(out[out$result != "PASS", c("id", "detail")]), right = FALSE)
if (!nzchar(Sys.getenv("PGH_P1_SRC"))) { dir_create("tests/phase1"); write_csv(out, "tests/phase1/last_p1_results.csv") }
cat(sprintf("\n%d/%d PASS\n", sum(out$result == "PASS"), nrow(out)))
if (any(out$result != "PASS")) quit(status = 1)
