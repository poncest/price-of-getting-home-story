# =============================================================================
# PGH · Phase 0B S10 (D5) regression tests (offline, synthetic data only)
# Run from the project root:   Rscript tests/phase0b/run_s10_tests.R
# S10-01..S10-14: D5 rules and C29–C40 on small frames.
# E01..E12: a fake project run through S9 stages A-C (frozen S9 code, with the
# approval gates) and then S10. Never touches outputs/, decisions/ or data/ of
# the real project: everything runs in a temporary directory.
# PGH_S10_SRC (optional) points to an alternative s10.R (mutation testing).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
S10_SRC <- Sys.getenv("PGH_S10_SRC", path(ROOT, "R/functions/s10.R"))
for (f in c("R/functions/provenance.R", "R/functions/cpi.R", "R/functions/acquire_0b.R", "R/functions/s5_checks.R",
            "R/functions/s6_s7.R", "R/functions/wquantile.R", "R/functions/s9.R", "R/config_phase0b.R"))
  sys.source(path(ROOT, f), envir = globalenv())
sys.source(S10_SRC, envir = globalenv())
wcache <- function(x, p) saveRDS(x, p); rcache <- function(p) readRDS(p)
rd <- function(f, ...) if (file_exists(f)) readr::read_csv(f, show_col_types = FALSE, guess_max = 1e5, ...) else tibble()
tmp <- path(tempdir(), paste0("pgh_s10_", sample.int(1e8, 1))); dir_create(tmp)
results <- list()
check <- function(id, scenario, ok, detail = "") {
  ok <- tryCatch(isTRUE(ok), error = function(e) { detail <<- paste("error:", conditionMessage(e)); FALSE })
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (ok) "PASS" else "FAIL", detail = paste(as.character(detail), collapse = " "))
}
near <- function(a, b, tol = 1e-12) isTRUE(all(abs(a - b) < tol))

# ------------------------------------------------------------------ verdicts (C31, C35)
rp <- seq(-0.05, 0.05, length.out = 11)           # primary: n = 11, range [-5%, +5%]
ra <- c(rp, -0.20, 0.30, 0.10, -0.12)             # all periods: n = 15, range [-20%, +30%]
check("S10-01", "D5 verdicts: inside primary -> not contradicted; outside primary inside all -> sensitive; outside both -> contradicted; n < 8 in either reference -> insufficient; undefined target or C4 -> not established (C4); inclusive bounds, no tolerance; near-boundary flag only",
      d5_verdict(0.01, rp, ra) == V_NC && d5_verdict(0.05, rp, ra) == V_NC && d5_verdict(-0.05, rp, ra) == V_NC &&
        d5_verdict(0.05 + 1e-12, rp, ra) == V_SEN && d5_verdict(0.2, rp, ra) == V_SEN && d5_verdict(0.30, rp, ra) == V_SEN &&
        d5_verdict(0.31, rp, ra) == V_CON && d5_verdict(-0.25, rp, ra) == V_CON &&
        d5_verdict(0.01, rp[1:7], ra) == V_INS && d5_verdict(0.01, rp, ra[1:7]) == V_INS && d5_verdict(0.9, rp[1:7], ra[1:7]) == V_INS &&
        d5_verdict(NA_real_, rp, ra) == V_C4 && d5_verdict(0.01, rp, ra, c4 = TRUE) == V_C4 && d5_verdict(Inf, rp, ra) == V_C4 &&
        near_boundary(0.05 + 1e-12, rp, ra) && !near_boundary(0.01, rp, ra) && length(D5_VERDICTS) == 5)

vt <- function(v) tibble(unit = rep(c("SJU", ISLAND), each = 3), statistic = rep(STATS, 2), verdict = v)
u2 <- c("SJU", ISLAND)
check("S10-02", "Overall rule (clarification 3): all not contradicted -> not contradicted; one sensitive, one contradicted, one insufficient, one C4, a missing row, a duplicated row, an NA, an extra unit, or no units -> not established",
      d5_overall(vt(rep(V_NC, 6)), u2) == OVERALL_NC &&
        d5_overall(vt(c(V_SEN, rep(V_NC, 5))), u2) == OVERALL_NE && d5_overall(vt(c(rep(V_NC, 5), V_CON)), u2) == OVERALL_NE &&
        d5_overall(vt(c(V_NC, V_INS, rep(V_NC, 4))), u2) == OVERALL_NE && d5_overall(vt(c(rep(V_NC, 4), V_C4, V_NC)), u2) == OVERALL_NE &&
        d5_overall(vt(rep(V_NC, 6))[-2, ], u2) == OVERALL_NE && d5_overall(bind_rows(vt(rep(V_NC, 6))[-2, ], vt(rep(V_NC, 6))[1, ]), u2) == OVERALL_NE &&
        d5_overall(vt(c(NA, rep(V_NC, 5))), u2) == OVERALL_NE &&
        d5_overall(bind_rows(vt(rep(V_NC, 6)), tibble(unit = "XXX", statistic = "S-a", verdict = V_NC)), u2) == OVERALL_NE &&
        d5_overall(vt(rep(V_NC, 6))[0, ], character()) == OVERALL_NE)

h <- hrdt(c(0.01, 0.02, 0.03, 0.04, 0.10)); h0 <- hrdt(numeric())
check("S10-03", "HRDT: up = max - median, down = median - min, ordinary median of the reference values (C36); empty reference -> NA; labelled as conditional historical-range threshold",
      near(h[["median"]], 0.03) && near(h[["hrdt_up"]], 0.07) && near(h[["hrdt_down"]], 0.02) && h[["n"]] == 5 &&
        is.na(h0[["hrdt_up"]]) && h0[["n"]] == 0)

# ------------------------------------------------------------------ references (C34)
sp <- s10_pair_spec(); rf <- sp[sp$role == "reference", ]
yrs <- function(s, prim) sort(rf$year[rf$statistic == s & rf$primary == prim])
check("S10-04", "References: S-b/S-c 2010-2024 (15), S-a 2011-2024 (14); primary 11/11/10; date-based shocks reproduce D5 lists (2017, 2018, 2020, 2021); S-a 2019 (2018Q3->2019Q3) and 2022 (2021Q3->2022Q3) are NOT shock comparisons; targets 2024Q3/2025Q2 -> 2025Q3, DB1B -> DB1C",
      sum(rf$statistic == "S-b") == 15 && sum(rf$statistic == "S-c") == 15 && sum(rf$statistic == "S-a") == 14 &&
        length(yrs("S-b", TRUE)) == 11 && length(yrs("S-c", TRUE)) == 11 && length(yrs("S-a", TRUE)) == 10 &&
        shock_lists_match(sp) && 2019 %in% yrs("S-a", TRUE) && 2022 %in% yrs("S-a", TRUE) && !(2017 %in% yrs("S-b", TRUE)) &&
        all(rf$era1 == "DB1B" & rf$era2 == "DB1B") &&
        identical(sp$p1[sp$role == "target"], c("2024Q3", "2025Q2", "2025Q2")) && all(sp$era2[sp$role == "target"] == "DB1C") &&
        !any(sp$primary[sp$role == "target"]))
old_sp <- SHOCK_PERIODS; SHOCK_PERIODS <- list(maria = c("2017Q3", "2018Q2"), covid = c("2020Q2", "2021Q1"))
mm <- shock_lists_match(s10_pair_spec()); SHOCK_PERIODS <- old_sp
check("S10-04b", "A shock period that differs from ground rule 5 (COVID ending 2021Q1) no longer reproduces D5's year lists (blocking check S10-I11 would fail)", !mm)

# ------------------------------------------------------------------ fixed basket (C32)
r1 <- tibble(Origin = c("A", "A", "A", "B", "C"), Passengers = c(1, 1, 1, 1, 2), fare_real = c(100, 110, 120, 300, 50))
r2 <- tibble(Origin = c("A", "B", "B", "B", "D"), Passengers = c(1, 1, 1, 1, 4), fare_real = c(105, 310, 320, 330, 999))
fb <- fixed_basket(r1, r2)
naive_origin_medians <- 0.75 * 105 + 0.25 * 320                          # a weighted combination of origin medians (NOT D5)
check("S10-05", "Fixed basket known answer: basket {A, B}; Q2 term 110 (basket records, own weights); Q3 term 105 = ONE weighted median of records reweighted to Q2 shares (A 0.75, B 0.25); not the unweighted Q3 basket median (310) nor a combination of origin medians; excluded shares Q2 1/3, Q3 1/2",
      fb$basket_origins == 2 && fb$origins_q1_only == 1 && fb$origins_q2_only == 1 && fb$m1 == 110 && fb$m2 == 105 &&
        near(fb$value, 105 / 110 - 1) && fb$m2 != naive_origin_medians && fb$m2 != wmedian(r2$fare_real[r2$Origin %in% c("A", "B")], rep(1, 4)) &&
        near(fb$excluded_share_q1, 1 / 3) && near(fb$excluded_share_q2, 1 / 2))
set.seed(7); big1 <- tibble(Origin = sample(LETTERS[1:6], 400, TRUE), Passengers = sample(1:5, 400, TRUE), fare_real = runif(400, 50, 600))
big2 <- tibble(Origin = sample(LETTERS[2:8], 300, TRUE), Passengers = sample(1:5, 300, TRUE), fare_real = runif(300, 50, 600))
fbb <- fixed_basket(big1, big2)
# Independent re-implementation of the reweighting (loop, no tapply) for the same records
bk <- intersect(unique(big1$Origin), unique(big2$Origin)); b1 <- big1[big1$Origin %in% bk, ]; b2 <- big2[big2$Origin %in% bk, ]
w <- numeric(nrow(b2)); for (i in seq_len(nrow(b2))) { o <- b2$Origin[i]
  w[i] <- b2$Passengers[i] * (sum(b1$Passengers[b1$Origin == o]) / sum(b1$Passengers)) / (sum(b2$Passengers[b2$Origin == o]) / sum(b2$Passengers)) }
check("S10-06", "Weight conservation: reweighted Q3 origin shares equal Q2 basket shares and the Q3 basket total is conserved (errors < 1e-9); result equals an independent loop implementation",
      fbb$weight_share_max_err < 1e-9 && fbb$weight_total_rel_err < 1e-9 &&
        near(fbb$value, wquantile(b2$fare_real, w, 0.5) / wquantile(b1$fare_real, b1$Passengers, 0.5) - 1) && near(sum(w), sum(b2$Passengers), 1e-9))
fbm <- fixed_basket(bind_rows(r1, tibble(Origin = NA_character_, Passengers = 5, fare_real = 1)), r2)
fbe <- fixed_basket(r1[r1$Origin == "C", ], r2[r2$Origin == "D", ])
check("S10-07", "Missing origin: counted and excluded from the basket, counts toward the excluded share; empty basket -> value NA (never imputed), excluded shares 1",
      fbm$missing_origin_records == 1 && fbm$m2 == 105 && fbm$m1 == 110 && near(fbm$excluded_share_q1, 7 / 11) &&
        fbe$basket_origins == 0 && is.na(fbe$value) && fbe$excluded_share_q1 == 1 && fbe$excluded_share_q2 == 1)

# ------------------------------------------------------------------ evaluation: C4 and eligibility (C34d, C35)
mk_cells <- function(u, unsup = character(), notden = character()) {
  ps <- setdiff(unique(c(sp$p1, sp$p2)), "2025Q3")
  bind_rows(tibble(airport = u, era = "DB1B", period_q = ps), tibble(airport = u, era = "DB1C", period_q = "2025Q3")) |>
    mutate(in_denominator = !(period_q %in% notden), fare_status = if_else(period_q %in% unsup, "insufficient sample", "supported"),
           median_real = 200 + 3 * (q_parse(period_q) %% 7))
}
mk_kept <- function(u, ps, drop_origin = NULL) bind_rows(lapply(ps, function(p) tibble(era = if (p == "2025Q3") "DB1C" else "DB1B", period_q = p, airport = u,
  Passengers = 1, fare = 1, fare_real = 150 + (1:20) * (1 + q_parse(p) %% 5), Origin = rep(c("JFK", "MCO"), 10)))) |>
  filter(!(paste(period_q, Origin) %in% drop_origin))
cells_ok <- mk_cells("SJU"); ps_all <- unique(c(sp$p1, sp$p2))
ev_ok <- s10_evaluate("SJU", cells_ok, mk_kept("SJU", ps_all), sp); vr_ok <- s10_verdicts("SJU", ev_ok$pairs)
ev_c4 <- s10_evaluate("SJU", mk_cells("SJU", unsup = "2025Q2"), mk_kept("SJU", ps_all), sp); vr_c4 <- s10_verdicts("SJU", ev_c4$pairs)$verdicts
ev_bk <- s10_evaluate("SJU", cells_ok, mk_kept("SJU", ps_all, drop_origin = c("2025Q3 JFK", "2025Q3 MCO")) |>
                        bind_rows(tibble(era = "DB1C", period_q = "2025Q3", airport = "SJU", Passengers = 1, fare = 1, fare_real = 300, Origin = "ATL")), sp)
vr_bk <- s10_verdicts("SJU", ev_bk$pairs)$verdicts
check("S10-08", "C4: target quarter 2025Q2 not supported -> S-b and S-c 'not established (C4)' with no numerical verdict even with full references; S-a unaffected; empty target basket -> C4 for S-c only",
      all(vr_c4$verdict[vr_c4$statistic %in% c("S-b", "S-c")] == V_C4) && vr_c4$verdict[vr_c4$statistic == "S-a"] != V_C4 &&
        all(vr_c4$n_primary[vr_c4$statistic == "S-b"] == 11) && all(nzchar(vr_c4$c4_reason[vr_c4$statistic %in% c("S-b", "S-c")])) &&
        vr_bk$verdict[vr_bk$statistic == "S-c"] == V_C4 && vr_bk$verdict[vr_bk$statistic == "S-b"] != V_C4 &&
        d5_overall(vr_c4, "SJU") == OVERALL_NE && all(vr_ok$verdicts$n_primary == c(10, 11, 11)) && all(vr_ok$verdicts$n_all == c(14, 15, 15)))
unsup_q2 <- paste0(2010:2016, "Q2")                                          # 7 primary Q2 quarters unsupported
ev_in <- s10_evaluate("SJU", mk_cells("SJU", unsup = unsup_q2), mk_kept("SJU", ps_all), sp); vr_in <- s10_verdicts("SJU", ev_in$pairs)$verdicts
ev_nd <- s10_evaluate("SJU", mk_cells("SJU", notden = "2012Q3"), mk_kept("SJU", ps_all), sp)
nd <- ev_nd$pairs |> filter(role == "reference", p2 == "2012Q3" | p1 == "2012Q3")
ev_eb <- s10_evaluate("SJU", cells_ok, mk_kept("SJU", ps_all, drop_origin = c(paste0(c(2010:2013, 2015, 2016, 2019), "Q3 JFK"), paste0(c(2010:2013, 2015, 2016, 2019), "Q3 MCO"))) |>
                        bind_rows(tibble(era = "DB1B", period_q = paste0(c(2010:2013, 2015, 2016, 2019), "Q3"), airport = "SJU", Passengers = 1, fare = 1, fare_real = 300, Origin = "ATL")), sp)
vr_eb <- s10_verdicts("SJU", ev_eb$pairs)$verdicts
check("S10-09", "Eligibility: an unsupported reference quarter, or one outside the denominator, makes the pair ineligible with a reason; 7 unsupported primary Q2s leave 4 eligible primary pairs -> insufficient (S-b, S-c) -> overall not established; empty-basket references are ineligible (never imputed) and can only reduce n",
      all(!nd$eligible) && all(grepl("not supported", nd$reason)) &&
        all(vr_in$verdict[vr_in$statistic %in% c("S-b", "S-c")] == V_INS) && all(vr_in$n_primary[vr_in$statistic %in% c("S-b", "S-c")] == 4) &&
        d5_overall(vr_in, "SJU") == OVERALL_NE &&
        vr_eb$n_primary[vr_eb$statistic == "S-c"] == 4 && vr_eb$n_primary[vr_eb$statistic == "S-b"] == 11 && vr_eb$verdict[vr_eb$statistic == "S-c"] == V_INS &&
        sum(ev_eb$pairs$reason == "empty basket") == 7)
cells_na <- cells_ok; cells_na$median_real[cells_na$period_q == "2014Q3"] <- NA_real_
ev_na <- s10_evaluate("SJU", cells_na, mk_kept("SJU", ps_all), sp); uf <- undefined_failures(ev_na$pairs)
check("S10-09b", "Owner qualification to C34(d): a non-finite statistic with both quarters supported is flagged as an integrity failure (blocking S10-I14), while unsupported quarters and empty baskets are not",
      nrow(uf) >= 1 && all(uf$p1 == "2014Q3" | uf$p2 == "2014Q3") && nrow(undefined_failures(ev_eb$pairs)) == 0 && nrow(undefined_failures(ev_in$pairs)) == 0 &&
        nrow(undefined_failures(ev_ok$pairs)) == 0)
check("S10-10", "Nesting: primary reference keys are a subset of the all-periods keys and the all-periods range contains the primary range, for every unit and statistic",
      all(vr_ok$nesting$primary_subset) && all(vr_ok$nesting$inside_implies_all))

# ------------------------------------------------------------------ origin attachment (C32a)
od <- tibble(era = "DB1B", period_q = "2015Q1", Origin = c("JFK", "MCO", "BOS", "LAX", "SEA"), Dest = c("SJU", "SJU", "BQN", "SJU", "XXX"),
             OriginState = c("NY", "FL", "MA", "PR", "WA"), DestState = "PR", Passengers = c(1, 2, 1, 1, 1), fare = c(30, 20, 100, 80, 90), valid_flag = TRUE)
cpi_s <- list(q = c("2015Q1" = 300), base = 300)
scr <- screen_rule(od, c("SJU", "BQN"), "nominal25", cpi_s); ko <- s10_kept_origin(od, c("SJU", "BQN"), "nominal25", cpi_s, scr)
bad <- scr; bad$kept$Passengers[1] <- 9
check("S10-11", "Origin attachment = screen_rule() kept rows (floor, inbound, PR-origin and non-qualifying excluded) plus Origin; any divergence from screen_rule() stops",
      identical(select(ko, -Origin), scr$kept) && identical(ko$Origin, c("JFK", "BOS")) &&
        inherits(tryCatch(s10_kept_origin(od, c("SJU", "BQN"), "nominal25", cpi_s, bad), error = function(e) e), "error"))

# ------------------------------------------------------------------ disclosure (C37)
tok <- leak_tokens(props = c(0.1234567, -0.0456), dollars = c(312.456))
txt_hits <- c("change 12.35% here", "value 0.123 found", "neg -4.56 pp", "fare 312.46 usd", "ratio 0.12")
txt_safe <- c("R 4.3.3 and 4.56.1", "11 of 15 pairs", "2026-12-11 16:04", "approval 2", "1e-9 tolerance", "S10-I09", "0.000")
check("S10-12", "Leak scan: proportion, percent (incl. negative), dollar renderings are detected; whole numbers, counts, dates, times, version strings and zero strings are not",
      all(vapply(txt_hits, function(t) length(leak_scan_text(t, tok)) > 0, logical(1))) &&
        all(vapply(txt_safe, function(t) length(leak_scan_text(t, tok)) == 0, logical(1))))
check("S10-13", "Error messages: decimal numbers redacted before printing (C37d)",
      redact_numbers("median 312.456 vs -0.0456 in 2025Q3 (11 pairs)") == "median <number redacted> vs <number redacted> in 2025Q3 (11 pairs)")
rf2 <- s10_release_filter(c("x/s10_values.csv", "x/s10_reference.csv", "x/s10_hrdt.csv", "x/s10_basket.csv", "x/s10_verdicts.csv", "x/s10_decision.csv", "x/s10_report.md", "x/other.csv"))
check("S10-14", "Release filter: RESTRICTED (values, references, HRDT, basket) and unknown files refused; verdicts, decision and report allowed after review",
      identical(rf2$allowed, c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE)))

# ------------------------------------------------------------------ end to end (fake project)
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
            t100_row(y, mo, "EWR", "MAZ", "NJ", "Mayaguez, PR")) }))
for (y in 2010:2026) { f <- glue("data/raw/t100/T100_{y}.csv"); write_csv(filter(t100, YEAR == y), f); invisible(register_manual(f, "T100", as.character(y), reg = REG)) }
mk_cpi_file("data/raw/cpi/CUUR0000SA0_2026-12-11.txt"); invisible(register_manual("data/raw/cpi/CUUR0000SA0_2026-12-11.txt", "CPI", "2010-01+", reg = REG))
ORIG <- c("JFK", "MCO", "EWR", "ORD", "BOS"); OST <- c(JFK = "NY", MCO = "FL", EWR = "NJ", ORD = "IL", BOS = "MA")
recs <- function(dest, n, key) { i <- seq_len(n); k <- 3L + key %% 3L
  o <- ORIG[((i * 7L + key) %% k) + 1L]
  tibble(Dest = dest, Origin = o, OriginState = unname(OST[o]), fare = 60 + ((i * 37L + key * 11L) %% 340) + 15 * (o == "ORD")) }
NREC <- function(dest, per) if (dest == "MAZ" && per == "2025Q2") 50L else c(SJU = 150L, BQN = 120L, MAZ = 110L)[[dest]]   # MAZ 2025Q2 unsupported (C4)
bprov <- bind_rows(lapply(seq(q_index(2010, 1), q_index(2025, 2)), function(qi) { y <- qi %/% 4L; qq <- qi %% 4L + 1L
  d <- bind_rows(lapply(c("SJU", "BQN", "MAZ"), function(a) recs(a, NREC(a, q_label(qi)), qi + match(a, c("SJU", "BQN", "MAZ"))))) |>
    transmute(MktID = as.character(row_number()), Year = y, Quarter = qq, Origin, Dest, OriginState, DestState = "PR", Passengers = 1, MktFare = fare, BulkFare = 0, RPCarrier = "B6")
  f <- glue("data/interim/db1b_pr_{y}_Q{qq}.parquet"); wcache(d, f)
  tibble(source = "DB1B", period = q_label(qi), local_file = as.character(f), cache_md5 = prov_md5(f), processing_version = "0A-2") }))
write_csv(bprov, "data/interim/_provenance.csv")
cprov <- bind_rows(lapply(seq(ym_index(2025, 7), ym_index(2026, 8)), function(m) { per <- sprintf("%d%02d", m %/% 12L, m %% 12L + 1L)
  z <- glue("data/raw/db1c/DB1C.MARKET.{per}.01JAN2027.csv.zip"); writeLines(per, z); invisible(register_manual(z, "DB1C", per, reg = REG))
  d <- bind_rows(recs("SJU", 60, m), recs("BQN", 50, m + 1), recs("MAZ", 40, m + 2)) |>
    transmute(MktID = sprintf("%s%06d", per, row_number()), RpYear = m %/% 12L, RpMonth = m %% 12L + 1L, RpQuarter = (RpMonth - 1L) %/% 3L + 1L,
              SchFlYear = RpYear, SchFlMonth = RpMonth, SchFlQuarter = RpQuarter, Origin, Dest, OriginState, DestState = "PR",
              Passengers = 1, MktAmount = fare, V_Yield = if_else(row_number() %% 10 == 0, NA_character_, "0"))
  cf <- glue("data/interim/db1c_pr_{per}.parquet"); wcache(d, cf)
  tibble(source = "DB1C", period = per, raw_file = as.character(z), raw_md5 = prov_md5(z), register_id = "", rows_total = "1", rows_pr = "1",
         reporting_months = per, mktid_duplicates = "0", mktid_prefix_mismatches = "0", v_yield_raw_counts = "", cache_file = as.character(cf),
         cache_md5 = prov_md5(cf), processing_version = DB1C_PROCESSING_VERSION, cached_at = "") }))
write_csv(cprov, "data/interim/_provenance_db1c.csv")
O <- "outputs/phase0b"; S9ARGS <- list(out = O, read_fun = rcache, reg_file = REG)
S10 <- function(...) do.call(run_s10, modifyList(list(out = O, read_fun = rcache, reg_file = REG, approvals_file = APR, s9c_archive = ARCH), list(...)))
snap <- function() { f <- c(dir_ls(O, recurse = TRUE, type = "file"), dir_ls("decisions", recurse = TRUE, type = "file"), dir_ls("data", recurse = TRUE, type = "file"))
  f <- f[!grepl("/s10_", f) & path_file(f) != "s10_approval.csv"]; setNames(prov_md5(f), f) }

r0 <- S10()
check("E01", "S10 before any S9 approval: G01 blocking FAIL; fail-closed (no result tables, no manifest); failure evidence written",
      r0$blocking_fail && r0$checks$status[r0$checks$id == "S10-G01"] == "FAIL" && !file_exists(path(O, "s10_values.csv")) &&
        !file_exists(path(O, "s10_disclosure_manifest.csv")) && file_exists(path(O, "s10_failed_run/failure_evidence.csv")))
# S9 stages with the frozen code and approval gates
writeLines("# D7 decision (test)", "decisions/d7.md"); writeLines("# D4 decision (test)", "decisions/d4.md")
invisible(do.call(run_s9a, S9ARGS)); d7o <- rd(path(O, "s9a_decision.csv"))$rule_outcome
invisible(approve_stage("d7", if (d7o == "linear") "linear" else "geometric", "decisions/d7.md", O, APR))
invisible(do.call(run_s9b, c(S9ARGS, approvals_file = APR))); d4o <- rd(path(O, "s9b_decision.csv"))$rule_outcome
invisible(approve_stage("d4", d4o, "decisions/d4.md", O, APR))
rc <- do.call(run_s9c, c(S9ARGS, approvals_file = APR))
r2 <- S10()
check("E02", "S9 approved and stage C run, but no archived stage C evidence: G02 blocking FAIL, fail-closed",
      !rc$blocking_fail && r2$blocking_fail && r2$checks$status[r2$checks$id == "S10-G01"] == "PASS" && r2$checks$status[r2$checks$id == "S10-G02"] == "FAIL" &&
        !file_exists(path(O, "s10_values.csv")))
dir_create(ARCH); for (f in S10_S9C_FILES) file_copy(path(O, f), path(ARCH, f), overwrite = TRUE)
before <- snap(); apr_before <- readLines(APR)
r3 <- S10(); vt3 <- rd(path(O, "s10_verdicts.csv")); dec3 <- rd(path(O, "s10_decision.csv"), col_types = cols(.default = "c"))
st3 <- function(id) r3$checks$status[r3$checks$id == id]
check("E03", "Full fake run: all blocking checks PASS (G01, G02, inputs, I09-I13, L01); units = discovered airports (BQN, MAZ, SJU) + island-wide = 12 verdict rows; reconciliation reports the difference (non-blocking); CPI and floor taken from approvals 1 and 2",
      !r3$blocking_fail && all(st3(c("S10-G01", "S10-G02", "S10-I09", "S10-I10", "S10-I11", "S10-I12", "S10-I13", "S10-I14", "S10-L01")) == "PASS") &&
        any(grepl("^S10-I0", r3$checks$id)) && !any(grepl("^S9-", r3$checks$id)) &&
        setequal(unique(vt3$unit), c("BQN", "MAZ", "SJU", ISLAND)) && nrow(vt3) == 12 && st3("S10-R01") == "FAIL" &&
        !r3$checks$blocking[r3$checks$id == "S10-R01"] && dec3$cpi_method == read_approvals(APR)$decision[1] && dec3$primary_floor == d4o &&
        dec3$d7_approval_id == "1" && dec3$d4_approval_id == "2")
check("E04", "Clarification 6: S10 leaves every S9/S7 output, the S9 approvals file, archived evidence and all data byte-identical; it writes only s10_* files",
      identical(snap(), before) && identical(readLines(APR), apr_before) &&
        all(grepl("^s10_", path_file(setdiff(dir_ls(O), names(before))))))
check("E05", "Verdict table: only D5 verdicts; one row per discovered unit x statistic; overall = the C35 rule applied to the table; MAZ (2025Q2 unsupported) S-b and S-c are 'not established (C4)'; overall therefore not established",
      all(vt3$verdict %in% D5_VERDICTS) && !anyDuplicated(vt3[, c("unit", "statistic")]) &&
        dec3$overall_verdict == d5_overall(vt3, c("BQN", "MAZ", "SJU", ISLAND)) && dec3$rule_outcome == OUTCOME_TOKEN[[dec3$overall_verdict]] &&
        all(vt3$verdict[vt3$unit == "MAZ" & vt3$statistic %in% c("S-b", "S-c")] == V_C4) && dec3$overall_verdict == OVERALL_NE)
# Independent recomputation of the targets with the frozen S9 functions
cm <- cpi_methods(read_bls_cpi("data/raw/cpi/CUUR0000SA0_2026-12-11.txt")); cl <- cpi_lookup(cm, read_approvals(APR)$decision[1])
odb <- bind_rows(lapply(bprov$local_file, function(f) readRDS(f))) |>
  transmute(era = "DB1B", period_q = sprintf("%dQ%d", Year, Quarter), Origin, Dest, OriginState, DestState, Passengers, fare = MktFare, valid_flag = BulkFare %in% 0)
odc <- bind_rows(lapply(cprov$cache_file, function(f) readRDS(f))) |> mutate(period_q = sprintf("%dQ%d", RpYear, RpQuarter)) |>
  transmute(era = "DB1C", period_q, Origin, Dest, OriginState, DestState, Passengers, fare = MktAmount, valid_flag = V_Yield %in% "0")
odx <- bind_rows(odb, odc) |>
  filter(period_q %in% c("2024Q3", "2025Q2", "2025Q3"))
kx <- screen_rule(odx, c("BQN", "MAZ", "SJU"), d4o, cl)$kept |> mutate(Origin = s10_kept_origin(odx, c("BQN", "MAZ", "SJU"), d4o, cl, screen_rule(odx, c("BQN", "MAZ", "SJU"), d4o, cl))$Origin)
mx <- function(a, era, p) { k <- kx[kx$airport == a & kx$era == era & kx$period_q == p, ]; wmedian(k$fare_real, k$Passengers) }
v3 <- rd(path(O, "s10_values.csv"))
fbx <- fixed_basket(kx[kx$airport == "SJU" & kx$period_q == "2025Q2", ], kx[kx$airport == "SJU" & kx$era == "DB1C" & kx$period_q == "2025Q3", ])
kxi <- function(p, era) kx[kx$era == era & kx$period_q == p, ]
check("E06", "Targets reproduce an independent recomputation: SJU S-a and S-b from passenger-weighted medians; SJU and island-wide S-c from the fixed basket on screen_rule() records",
      near(v3$value[v3$unit == "SJU" & v3$statistic == "S-a"], mx("SJU", "DB1C", "2025Q3") / mx("SJU", "DB1B", "2024Q3") - 1, 1e-12) &&
        near(v3$value[v3$unit == "SJU" & v3$statistic == "S-b"], mx("SJU", "DB1C", "2025Q3") / mx("SJU", "DB1B", "2025Q2") - 1, 1e-12) &&
        near(v3$value[v3$unit == "SJU" & v3$statistic == "S-c"], fbx$value, 1e-12) &&
        near(v3$value[v3$unit == ISLAND & v3$statistic == "S-c"], fixed_basket(kxi("2025Q2", "DB1B"), kxi("2025Q3", "DB1C"))$value, 1e-12) &&
        is.na(v3$value[v3$unit == "MAZ" & v3$statistic == "S-b"]))
man <- rd(path(O, "s10_disclosure_manifest.csv")); rep_txt <- readLines(path(O, "s10_report.md"))
check("E07", "Disclosure: manifest classifies every S10 file; RESTRICTED values never appear in any eligible file or the console (independent scan); report and console carry no decimal number at all; a dollar rendering of a target median is detected",
      setequal(man$file, names(S10_DISCLOSURE)) && all(startsWith(man$classification[man$file %in% S10_RESTRICTED], "RESTRICTED")) &&
        sum(leak_scan_files(path(O, S10_ELIGIBLE), restricted_tokens(O))$hits) == 0 && length(leak_scan_text(r3$console, restricted_tokens(O))) == 0 &&
        length(decimal_tokens(rep_txt)) == 0 && length(decimal_tokens(r3$console)) == 0 &&
        { m2 <- v3$m2[is.finite(v3$m2)][1]; writeLines(c(rep_txt, sprintf("median %.2f", m2)), path(tmp, "probe.md"))
          leak_scan_files(path(tmp, "probe.md"), restricted_tokens(O))$hits == 1 })
check("E08", "Report: O1, island-wide destination composition, V_Yield, AC18 and the conditional HRDT label are disclosed; it never calls HRDT power or a minimum detectable effect and never uses 'pass' as a D5 verdict",
      any(grepl("O1", rep_txt)) && any(grepl("destination composition is not fixed", rep_txt)) && any(grepl("V_Yield", rep_txt)) && any(grepl("AC18", rep_txt)) &&
        any(grepl("historical-range detection threshold", rep_txt)) && !any(grepl("power|minimum detectable", rep_txt, ignore.case = TRUE)) &&
        !any(grepl("pass", vt3$verdict, ignore.case = TRUE)) && all(rd(path(O, "s10_hrdt.csv"))$label == "historical-range detection threshold (conditional on the median-change assumption)"))
# Approval 3 (C38): refusals, acceptance, voiding
writeLines(c("# D5 decision (test)", glue("Overall: {dec3$overall_verdict}.")), "decisions/d5.md")
vleak <- read_csv(path(O, "s10_values.csv"), show_col_types = FALSE)$value; vleak <- vleak[is.finite(vleak)][1]
writeLines(c("# D5 decision (test)", sprintf("SJU S-b change %.2f%%", 100 * vleak)), "decisions/d5_leak.md")
wrong <- if (dec3$rule_outcome == "not_established") "not_contradicted" else "not_established"
x1 <- approve_s10(wrong, "decisions/d5.md", O, APR10, APR); x2 <- approve_s10(dec3$rule_outcome, "decisions/missing.md", O, APR10, APR)
x3 <- approve_s10(dec3$rule_outcome, "decisions/d5_leak.md", O, APR10, APR); x4 <- approve_s10(dec3$rule_outcome, "decisions/d5.md", O, APR10, APR)
check("E09", "Approval 3: a decision contradicting the rule outcome, a missing record, and a record quoting a RESTRICTED value are refused; the correct one is appended to the separate S10 file with approvals 1-2 ids and fingerprints; S9 approvals file unchanged",
      !x1$ok && grepl("preregistered rule", x1$msg) && !x2$ok && !x3$ok && grepl("RESTRICTED", x3$msg) && x4$ok && nrow(read_s10_approvals(APR10)) == 1 &&
        read_s10_approvals(APR10)$s9_d7_approval_id == "1" && read_s10_approvals(APR10)$s9_d4_fingerprint == read_approvals(APR)$results_fingerprint[2] &&
        identical(readLines(APR), apr_before) && !is.null(valid_s10_approval(O, APR10, APR)))
writeLines("# D5 decision (edited after approval)", "decisions/d5.md"); v_edit <- valid_s10_approval(O, APR10, APR)
writeLines(c("# D5 decision (test)", glue("Overall: {dec3$overall_verdict}.")), "decisions/d5.md")
writeLines("# D4 decision (edited)", "decisions/d4.md"); v_s9 <- valid_s10_approval(O, APR10, APR); r_s9 <- S10()
writeLines("# D4 decision (test)", "decisions/d4.md")
check("E10", "Approval 3 is void if its decision record is edited or if S9 approval 2 becomes invalid; S10 itself is then blocked at G01",
      is.null(v_edit) && is.null(v_s9) && r_s9$blocking_fail && r_s9$checks$status[r_s9$checks$id == "S10-G01"] == "FAIL")
# I09: stage C outputs and archive consistently tampered -> recomputation no longer reproduces them
r_ok <- S10(); for (d in c(O, ARCH)) { f <- path(d, "s9c_coverage_cells.csv"); x <- read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE)
  i <- which(x$fare_status == "supported")[1]; x$sampled_pax[i] <- "1"; write_csv(x, f, na = "") }
r_i9 <- S10()
check("E11", "I09: if the stage C cell table (and its archive) no longer match what S10 recomputes, S10-I09 is a blocking FAIL and the run is fail-closed",
      !r_ok$blocking_fail && r_i9$blocking_fail && r_i9$checks$status[r_i9$checks$id == "S10-I09"] == "FAIL" && !file_exists(path(O, "s10_values.csv")))
invisible(do.call(run_s9c, c(S9ARGS, approvals_file = APR))); for (f in S10_S9C_FILES) file_copy(path(O, f), path(ARCH, f), overwrite = TRUE)
r_lk <- S10(.test_inject_leak = TRUE); left <- dir_ls(O, regexp = "/s10_[^/]*$")
fe <- rd(path(O, "s10_failed_run/failure_evidence.csv"), col_types = cols(.default = "c"))
check("E12", "Leak injection (a RESTRICTED value written into a check detail): S10-L01 blocking FAIL; every S10 result, eligible file and manifest removed; evidence holds file names and hit counts only; console carries no value",
      r_lk$blocking_fail && !any(path_file(left) %in% c(names(S10_DISCLOSURE)[names(S10_DISCLOSURE) != "s10_report.md"], "s10_disclosure_manifest.csv")) &&
        nrow(fe) >= 1 && sum(as.integer(fe$hits)) >= 1 && length(decimal_tokens(unlist(fe))) == 0 && length(decimal_tokens(r_lk$console)) == 0 &&
        length(decimal_tokens(readLines(path(O, "s10_report.md")))) == 0)
p <- bprov$local_file[5]; wcache(readRDS(p)[-1, ], p); r_cc <- S10()
check("E13", "Changed DB1B cache: shared input check reported as S10-I03, blocking FAIL, fail-closed",
      r_cc$blocking_fail && r_cc$checks$status[r_cc$checks$id == "S10-I03"] == "FAIL" && !file_exists(path(O, "s10_values.csv")))
setwd(old)

out <- bind_rows(results)
print(as.data.frame(out[, c("id", "result", "scenario")]), right = FALSE)
if (any(out$result != "PASS")) print(as.data.frame(out[out$result != "PASS", c("id", "detail")]), right = FALSE)
if (!nzchar(Sys.getenv("PGH_S10_SRC"))) { dir_create("tests/phase0b"); write_csv(out, "tests/phase0b/last_s10_results.csv") }
cat(sprintf("\n%d/%d PASS\n", sum(out$result == "PASS"), nrow(out)))
if (any(out$result != "PASS")) quit(status = 1)
