# =============================================================================
# PGH · Phase 0B S8 (D6) regression tests (offline, synthetic data)
# Run from the project root:   Rscript tests/phase0b/run_s8_tests.R
# R01–R25: rules of D6 / C5 / C10–C14 on small frames. E01–E05: run_s8() on a
# fake project (registered T-100 2010-01..2026-09, DB1B and DB1C caches).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
for (f in c("R/functions/provenance.R", "R/functions/acquire_0b.R", "R/functions/s5_checks.R",
            "R/functions/s6_s7.R", "R/functions/s8.R", "R/config_phase0b.R"))
  sys.source(path(ROOT, f), envir = globalenv())
wcache <- function(x, p) saveRDS(x, p); rcache <- function(p) readRDS(p)
tmp <- path(tempdir(), paste0("pgh_s8_", sample.int(1e8, 1))); dir_create(tmp)
results <- list()
check <- function(id, scenario, ok, detail = "") {
  ok <- tryCatch(isTRUE(ok), error = function(e) { detail <<- paste("error:", conditionMessage(e)); FALSE })
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (ok) "PASS" else "FAIL", detail = paste(as.character(detail), collapse = " "))
}

t100_row <- function(y, m, o = "JFK", d = "SJU", os = "NY", ds = "PR", cls = "F", seats = "150", pax = "100",
                     car = "B6", ent = "06673", city = "San Juan, PR") {
  tibble(DEPARTURES_SCHEDULED = "1", DEPARTURES_PERFORMED = "1", PAYLOAD = "0", SEATS = seats, PASSENGERS = pax,
         FREIGHT = "0", MAIL = "0", DISTANCE = "1598", RAMP_TO_RAMP = "0", AIR_TIME = "0",
         UNIQUE_CARRIER = car, UNIQUE_CARRIER_ENTITY = ent, ORIGIN_AIRPORT_ID = o, DEST_AIRPORT_ID = d,
         ORIGIN = o, DEST = d, DEST_CITY_NAME = city, ORIGIN_STATE_ABR = os, DEST_STATE_ABR = ds,
         AIRCRAFT_TYPE = "694", AIRCRAFT_CONFIG = "1", YEAR = as.character(y), MONTH = as.character(m), CLASS = cls) |>
    mutate(ym = ym_index(y, m))
}
od_rows <- function(era, per, dest, n, pax = 1, os = "NY", ds = "PR", rp = "B6", ...)
  tibble(era, period_q = per, Origin = "JFK", Dest = dest, OriginState = os, DestState = ds, Passengers = pax, RPCarrier = rp, ...)[rep(1, n), ]

# Ratio-table builder for unit tests: eligible complete sources unless overridden.
mk_rt <- function(num, den, quarters, survey_ok = TRUE, t100_ok_q = quarters$q, airports = "SJU") {
  mst <- tibble(ym = seq(min(ym_of_q(min(quarters$q))), max(ym_of_q(max(quarters$q)))), status = "complete")
  mst$status[!(q_of_ym(mst$ym) %in% t100_ok_q)] <- "missing"
  ratio_table(airports, quarters, num, den, tibble(era = quarters$era, period_q = quarters$period_q, source_ok = survey_ok), mst)
}
qtab <- function(era, qs) tibble(era = era, q = qs, period_q = q_label(qs))

# ------------------------------------------------------------------ numerator / denominator
od <- bind_rows(od_rows("DB1B", "2015Q1", "SJU", 3, MktFare = 0, BulkFare = 1),     # fare/validity columns present but ignored
                od_rows("DB1C", "2025Q3", "SJU", 3, MktAmount = 0, V_Yield = NA),
                od_rows("DB1B", "2015Q1", "SJU", 1, pax = 0), od_rows("DB1B", "2015Q1", "SJU", 1, pax = NA),
                od_rows("DB1B", "2015Q1", "SJU", 1, os = "VI"), od_rows("DB1B", "2015Q1", "SJU", 1, os = "PR", ds = "NY"),
                od_rows("DB1B", "2015Q1", "ZZZ", 1))
nm <- survey_numerator(od, "SJU")
check("R01", "Numerator uses geographic + weight screens only: BulkFare = 1, $0 fares and blank V_Yield still counted; zero/missing weights, territory, outbound and non-qualifying destinations dropped",
      nm$survey_sampled[nm$era == "DB1B"] == 3 && nm$survey_sampled[nm$era == "DB1C"] == 3)
check("R02", "Expansion k = 10 (DB1B) and 2.5 (DB1C) applied to SAMPLED passengers",
      nm$survey_expanded[nm$era == "DB1B"] == 30 && nm$survey_expanded[nm$era == "DB1C"] == 7.5)
check("R17", "No fare column used: numerator works without any fare column; s8.R never names MktFare/MktAmount",
      nrow(survey_numerator(select(od, -MktFare, -MktAmount, -BulkFare, -V_Yield), "SJU")) == 2 &&
        !any(grepl("MktFare|MktAmount", readLines(path(ROOT, "R/functions/s8.R"))[!grepl("^\\s*#", readLines(path(ROOT, "R/functions/s8.R")))])))

ins <- bind_rows(t100_row(2015, 1, pax = "100"), t100_row(2015, 1, cls = "G", seats = "0", pax = "0"), t100_row(2015, 1, cls = "L", pax = "50"),
                 t100_row(2015, 2, seats = "0", pax = "7"),                                     # class F, zero seats, passengers
                 t100_row(2015, 3, o = "STT", os = "VI"), t100_row(2015, 3, o = "BQN", os = "PR"))
dn <- t100_denominator(t100_inbound(ins), "SJU")
check("R04", "Denominator: class F, mainland origin only (class G/L, territory origin and intra-PR excluded)",
      dn$den$t100_pax[dn$den$q == q_index(2015, 1)] == 107 && dn$den$t100_f_rows[dn$den$q == q_index(2015, 1)] == 2)
check("R19", "Class F with zero seats and passengers > 0: kept in the PRIMARY denominator (C11), listed, and the seats > 0 alternative differs",
      nrow(dn$zero_seat_rows) == 1 && dn$zero_seat_rows$PASSENGERS == "7" && dn$den$t100_pax_seats_gt0[1] == 100 &&
        mk_rt(nm |> filter(era == "DB1B"), dn$den, qtab("DB1B", q_index(2015, 1)))$denominators_differ)

# ------------------------------------------------------------------ conditions
qs <- qtab("DB1B", q_index(2015, 1:4))
den4 <- tibble(airport = "SJU", q = q_index(2015, 1:4), t100_f_rows = c(5, 0, 5, 5), t100_pax = c(100, 0, 0, 100),
               t100_pax_seats_gt0 = c(100, 0, 0, 100), zero_seat_rows_with_pax = 0)
num4 <- tibble(era = "DB1B", period_q = q_label(q_index(2015, c(1, 2, 3))), airport = "SJU", survey_records = 1,
               survey_sampled = c(5, 4, 2), survey_expanded = c(50, 40, 20))
r4 <- mk_rt(num4, den4, qs, survey_ok = c(TRUE, TRUE, TRUE, TRUE))
r4b <- mk_rt(num4, den4, qs, survey_ok = c(FALSE, TRUE, TRUE, TRUE), t100_ok_q = q_index(2015, 1:3))
check("R05", "C5 conditions distinct: eligible / no scheduled service / zero transported passengers / missing source data (survey or T-100); R undefined, never imputed, not in reference",
      identical(r4$condition, c("eligible", "no scheduled service", "zero transported passengers", "eligible")) &&
        identical(r4b$condition[c(1, 4)], c("missing source data", "missing source data")) &&
        all(is.na(r4$R[2:3])) && all(is.na(r4b$R[c(1, 4)])))
check("R18", "Complete survey quarter with zero in-scope passengers and T-100 > 0: R = 0, eligible (not missing)",
      r4$R[4] == 0 && r4$condition[4] == "eligible")
check("R06", "Survey > 0 with no service or zero T-100 passengers is a cross-source inconsistency",
      identical(r4$cross_source_inconsistency, c(FALSE, TRUE, TRUE, FALSE)))
check("R22", "Independence from S7: an eligible quarter with only 5 sampled passengers (S7 'insufficient sample') keeps R and reference eligibility",
      r4$R[1] == 0.5 && !("fare_status" %in% names(r4)))

# ------------------------------------------------------------------ reference set and fences
allq <- bind_rows(qtab("DB1B", seq(q_index(2010, 1), q_index(2025, 2))), qtab("DB1C", q_index(2025, 3):q_index(2026, 2)))
den_all <- tibble(airport = "SJU", q = allq$q, t100_f_rows = 3, t100_pax = 1000, t100_pax_seats_gt0 = 1000, zero_seat_rows_with_pax = 0)
Rv <- 1 + ((allq$q %% 7) - 3) / 100                                       # 0.97 ... 1.03
num_all <- tibble(era = allq$era, period_q = allq$period_q, airport = "SJU", survey_records = 1,
                  survey_sampled = Rv * 1000 / D6_EXPANSION[allq$era], survey_expanded = Rv * 1000)
rt <- mk_rt(num_all, den_all, allq)
inref <- rt$period_q[rt$in_reference]
check("R07", "Reference = eligible DB1B 2013Q1-2025Q2 minus the 9 shock quarters (n = 41); 2010-2012, shock and DB1C quarters excluded",
      length(inref) == 41 && !any(c("2012Q4", "2017Q3", "2018Q2", "2020Q2", "2021Q2", "2025Q3") %in% inref) &&
        all(c("2013Q1", "2017Q2", "2018Q3", "2020Q1", "2021Q3", "2025Q2") %in% inref))
fe <- reference_fences(rt); r_ref <- rt$R[rt$in_reference]
m <- median(r_ref); ms <- 1.4826 * median(abs(r_ref - m))
check("R08a", "Fence = median +/- 3 x 1.4826 x MAD (computed independently)", abs(fe$median - m) < 1e-12 && abs(fe$mad_s - ms) < 1e-12 &&
        abs(fe$upper - (m + 3 * ms)) < 1e-12 && fe$n_reference == 41)
edge <- rt; edge$R[edge$period_q == "2010Q1"] <- fe$upper; edge$R[edge$period_q == "2010Q2"] <- fe$upper + 1e-9
edge$R[edge$period_q == "2025Q3"] <- fe$lower; edge$R[edge$period_q == "2017Q3"] <- fe$lower - 1e-9
fl <- flag_quarters(edge, fe)
g <- function(p) fl$quarter_flag[fl$period_q == p]
check("R08b", "Endpoints inclusive (C12): value on the fence not flagged; just outside flagged, incl. 2010-2012, shock and DB1C quarters (R11)",
      !g("2010Q1") && g("2010Q2") && !g("2025Q3") && g("2017Q3") && sum(fl$quarter_flag, na.rm = TRUE) == 2)
check("R11", "Quarter flags apply to every eligible quarter, in or out of the reference (2010Q2 and shock 2017Q3 flagged above)",
      !fl$in_reference[fl$period_q == "2010Q2"] && g("2010Q2") && g("2017Q3"))
neg <- tibble(airport = "SJU", n_reference = 10, median = 0.1, mad_s = 0.2, lower = 0.1 - 0.6, upper = 0.7, fence_type = "median +/- 3 x MAD_s")
check("R08c", "A negative lower bound is not truncated at zero (R = 0 is inside a fence whose lower bound is -0.5)",
      !flag_quarters(r4 |> mutate(R = c(0, NA, NA, 0)), neg)$quarter_flag[1])

few <- rt; few$in_reference <- few$in_reference & cumsum(few$in_reference) <= 7
f7 <- reference_fences(few); few8 <- rt; few8$in_reference <- few8$in_reference & cumsum(few8$in_reference) <= 8
check("R09", "n = 7 -> 'insufficient reference', no fence, no flags (NA); n = 8 -> fence",
      f7$fence_type == "insufficient reference" && all(is.na(flag_quarters(few, f7)$quarter_flag)) &&
        reference_fences(few8)$fence_type == "median +/- 3 x MAD_s")
deg <- rt; deg$R[deg$in_reference] <- 1; fd <- reference_fences(deg)
deg$R[deg$period_q == "2010Q1"] <- 1; deg$R[deg$period_q == "2010Q2"] <- 1.0001; deg$R[deg$period_q == "2025Q3"] <- 0.9999
fld <- flag_quarters(deg, fd)
deg2 <- rt; idx <- which(deg2$in_reference); deg2$R[idx] <- 1; deg2$R[idx[1:3]] <- c(1.5, 2, 0.8)   # MAD 0, spread values
fd2 <- reference_fences(deg2); deg2$R[deg2$period_q == "2010Q1"] <- 1.9; deg2$R[deg2$period_q == "2010Q2"] <- 2.1
fld2 <- flag_quarters(deg2, fd2)
check("R10", "MAD_s = 0 -> fence = reference [min, max], recorded", fd$fence_type == "MAD_s = 0: reference [min, max]" && fd$lower == 1 && fd$upper == 1 &&
        fd2$lower == 0.8 && fd2$upper == 2)
check("R25", "Degenerate interval: only values strictly outside are flagged (identical: 1 inside, 1.0001 and 0.9999 flagged; spread: 1.9 inside, 2.1 flagged)",
      !fld$quarter_flag[fld$period_q == "2010Q1"] && fld$quarter_flag[fld$period_q == "2010Q2"] && fld$quarter_flag[fld$period_q == "2025Q3"] &&
        !fld2$quarter_flag[fld2$period_q == "2010Q1"] && fld2$quarter_flag[fld2$period_q == "2010Q2"])

# ------------------------------------------------------------------ era shift
es_in <- era_shift(rt, fe)
hi <- rt; hi$R[hi$era == "DB1C"] <- fe$upper + 0.5
none <- rt; none$condition[none$era == "DB1C"] <- "missing source data"; none$R[none$era == "DB1C"] <- NA
two <- rt; two$condition[two$period_q %in% c("2025Q4", "2026Q2")] <- "no scheduled service"; two$R[two$period_q %in% c("2025Q4", "2026Q2")] <- NA
es2 <- era_shift(two, fe)
check("R12", "Era shift: DB1C median inside the fence -> no flag; outside -> FLAG", grepl("^no flag", es_in$verdict) && grepl("^FLAG", era_shift(hi, fe)$verdict))
check("R20", "No eligible DB1C quarter -> era shift 'not evaluable'; insufficient DB1B reference -> 'not evaluable'",
      era_shift(none, fe)$verdict == "not evaluable: no eligible DB1C quarter" &&
        grepl("insufficient", era_shift(rt, mutate(fe, fence_type = "insufficient reference"))$verdict))
check("R21", "Fewer than four eligible DB1C quarters: n reported, missing quarters named, median over the eligible ones",
      es2$db1c_eligible == 2 && grepl("2025Q4", es2$db1c_not_eligible) && grepl("2026Q2", es2$db1c_not_eligible) &&
        abs(es2$db1c_median_R - median(two$R[two$era == "DB1C" & two$condition == "eligible"])) < 1e-12)

# ------------------------------------------------------------------ SJU carrier check (C10)
cins <- bind_rows(t100_row(2011, 1, pax = "900", car = "B6"), t100_row(2011, 1, pax = "60", car = "US"),
                  t100_row(2011, 1, pax = "40", car = " "), t100_row(2011, 10, pax = "500", car = "AA"),
                  t100_row(2014, 1, pax = "999", car = "ZZ"))                                    # outside the window
cdb <- bind_rows(od_rows("DB1B", "2011Q1", "SJU", 2, rp = "B6"), od_rows("DB1B", "2011Q1", "SJU", 1, rp = "AA"),
                 od_rows("DB1B", "2011Q1", "SJU", 1, rp = NA), od_rows("DB1B", "2011Q4", "SJU", 1, rp = " B6 "))
cc <- carrier_check(t100_inbound(cins), cdb)
dq <- function(p, c) cc$detail$match_status[cc$detail$period_q == p & cc$detail$carrier_code == c]
s11 <- cc$summary[cc$summary$period_q == "2011Q1", ]
check("R13", "Exact code match only: B6 matched; US unmatched although AA is present (no inferred mapping of a code change)",
      dq("2011Q1", "B6") == "matched reporting-carrier code" && dq("2011Q1", "US") == "unmatched reporting-carrier code" &&
        dq("2011Q4", "AA") == "unmatched reporting-carrier code")
check("R14", "Unmatched reporting-carrier share = unmatched T-100 passengers / all T-100 passengers (60 / 1000)",
      s11$unmatched_reporting_carrier_pax == 60 && abs(s11$unmatched_reporting_carrier_share - 0.06) < 1e-12 && s11$t100_pax == 1000)
check("R15", "Operating-carrier match reported 'not available (C10)', status PARTIAL; comparison population stated (C17); labels never say 'absent from DB1B'",
      all(cc$detail$operating_carrier_match == "not available (C10)") && all(grepl("^PARTIAL", cc$summary$investigation_status)) &&
        !any(grepl("absent", c(cc$detail$match_status, names(cc$summary)))) &&
        all(grepl("positive weight", cc$detail$comparison_population)))
check("R23", "Missing codes reported explicitly: blank T-100 code -> '<missing>' (40 pax, not matched); DB1B missing RPCarrier counted, never matched",
      dq("2011Q1", "<missing>") == "missing T-100 carrier code (not matched)" && s11$missing_code_t100_pax == 40 && s11$db1b_missing_rpcarrier == 1 &&
        nrow(cc$summary) == 12 && !("2014Q1" %in% cc$summary$period_q))

# ------------------------------------------------------------------ end to end
rd <- function(f, ...) if (file_exists(f)) readr::read_csv(f, ...) else tibble()   # a missing file is a FAIL, not a crash
proj <- path(tmp, "proj"); dir_create(path(proj, c("data/raw/t100", "data/raw/db1c", "data/interim", "decisions/evidence", "outputs/phase0b")))
old <- setwd(proj); REG <- "decisions/evidence/acquisition_register.csv"
months <- seq(ym_index(2010, 1), ym_index(2026, 9))
t100 <- bind_rows(lapply(months, function(m) {
  y <- m %/% 12L; mo <- m %% 12L + 1L; qq <- q_of_ym(m)
  bind_rows(t100_row(y, mo, pax = "100"),
            if (y <= 2012) t100_row(y, mo, pax = "20", car = "US", ent = "20355"),
            if (!(qq %in% q_index(2020, 3:4))) t100_row(y, mo, o = "MCO", os = "FL", d = "BQN", pax = "50", city = "Aguadilla, PR"),
            if (y == 2026) t100_row(y, mo, o = "EWR", os = "NJ", d = "NEW", pax = "40", city = "New Place, PR"),
            t100_row(y, mo, o = "MIA", os = "FL", d = "CRG", cls = "G", seats = "0", pax = "0"))
}))
for (y in 2010:2026) { f <- glue("data/raw/t100/T100_{y}.csv"); write_csv(select(filter(t100, YEAR == y), -ym), f); invisible(register_manual(f, "T100", as.character(y), reg = REG)) }
vary <- function(qi) 28 + qi %% 5                                           # SJU sampled per DB1B quarter: R 0.93–1.07
bprov <- bind_rows(lapply(seq(q_index(2010, 1), q_index(2025, 2)), function(qi) {
  y <- qi %/% 4L; qq <- qi %% 4L + 1L
  d <- bind_rows(tibble(Dest = "SJU", n = if (qi == q_index(2016, 1)) 60 else vary(qi)), tibble(Dest = "BQN", n = if (qi %in% q_index(2020, 3:4)) 3 else 15)) |>
    uncount(n) |> mutate(MktID = as.character(row_number()), Year = y, Quarter = qq, Origin = "JFK", OriginState = "NY", DestState = "PR",
                         Passengers = 1, BulkFare = 0, MktFare = 200, RPCarrier = "B6")
  f <- glue("data/interim/db1b_pr_{y}_Q{qq}.parquet"); wcache(d, f)
  tibble(source = "DB1B", period = q_label(qi), local_file = as.character(f), cache_md5 = prov_md5(f), processing_version = "0A-2")
}))
write_csv(bprov, "data/interim/_provenance.csv")
cprov <- bind_rows(lapply(seq(ym_index(2025, 7), ym_index(2026, 8)), function(m) {
  per <- sprintf("%d%02d", m %/% 12L, m %% 12L + 1L)
  z <- glue("data/raw/db1c/DB1C.MARKET.{per}.01JAN2027.csv.zip"); writeLines(per, z); invisible(register_manual(z, "DB1C", per, reg = REG))
  d <- bind_rows(tibble(Dest = "SJU", n = 40), tibble(Dest = "BQN", n = 20), tibble(Dest = "NEW", n = if (m >= ym_index(2026, 1)) 16 else 0)) |> uncount(n) |>
    mutate(MktID = sprintf("%s%06d", per, row_number()), RpYear = m %/% 12L, RpMonth = m %% 12L + 1L, RpQuarter = (RpMonth - 1L) %/% 3L + 1L,
           SchFlYear = RpYear, SchFlMonth = RpMonth, SchFlQuarter = RpQuarter, Origin = "JFK", OriginState = "NY", DestState = "PR",
           Passengers = 1, MktAmount = 0, V_Yield = NA_character_)          # $0 and blank V_Yield: still in the D6 numerator
  cf <- glue("data/interim/db1c_pr_{per}.parquet"); wcache(d, cf)
  tibble(source = "DB1C", period = per, raw_file = as.character(z), raw_md5 = prov_md5(z), register_id = "", rows_total = "1", rows_pr = "1",
         reporting_months = per, mktid_duplicates = "0", mktid_prefix_mismatches = "0", v_yield_raw_counts = "", cache_file = as.character(cf),
         cache_md5 = prov_md5(cf), processing_version = DB1C_PROCESSING_VERSION, cached_at = "")
}))
write_csv(cprov, "data/interim/_provenance_db1c.csv")
run <- function(out, ...) run_s8(out = out, read_fun = rcache, reg_file = REG, quiet = TRUE, ...)
res <- run("outputs/phase0b", verify_raw_zips = TRUE)
rr <- rd("outputs/phase0b/s8_ratio.csv", show_col_types = FALSE)
gq <- function(a, p, col) rr[[col]][rr$airport == a & rr$period_q == p]
check("E01", "E2E clean project: blocking PASS; every S8 output written; 3 airports x 66 quarters (2026Q3 excluded, R03)",
      !res$blocking_fail && nrow(rr) == 3 * 66 && !any(rr$period_q == "2026Q3") &&
        all(file_exists(path("outputs/phase0b", c("s8_ratio.csv", "s8_fences.csv", "s8_era_shift.csv", "s8_inconsistencies.csv", "s8_zero_seat_class_f_rows.csv",
          "s8_sju_carriers.csv", "s8_sju_carrier_summary.csv", "s8_sju_trend.csv", "s8_checks.csv", "s8_report.md")))),
      paste(res$checks$id[res$checks$status == "FAIL"], collapse = ","))
check("E02", "E2E values: SJU 2016Q1 R = 2.0 flagged; DB1C SJU R = 300/300 = 1 (k = 2.5 on $0/blank-V_Yield rows); BQN 2020Q3 no service with survey > 0 listed (A2); NEW not eligible before 2026",
      gq("SJU", "2016Q1", "R") == 2 && gq("SJU", "2016Q1", "quarter_flag") && gq("SJU", "2025Q3", "R") == 1 &&
        gq("BQN", "2020Q3", "condition") == "no scheduled service" && gq("BQN", "2020Q3", "cross_source_inconsistency") &&
        gq("NEW", "2025Q4", "condition") == "no scheduled service" && gq("NEW", "2026Q1", "condition") == "eligible")
check("R16", "Diagnostic flags (2016Q1 outlier, A2 inconsistency) do not change the exit status", !res$blocking_fail &&
        all(res$checks$status[!res$checks$blocking] == "INFO"))
cs <- rd("outputs/phase0b/s8_sju_carrier_summary.csv", show_col_types = FALSE)
check("R24", "A2-type observations preserved in s8_inconsistencies.csv with their sampled passengers; no imputation (R stays NA)",
      { i <- rd("outputs/phase0b/s8_inconsistencies.csv", show_col_types = FALSE)
        all(c("2020Q3", "2020Q4") %in% i$period_q[i$airport == "BQN"]) && all(i$survey_sampled[i$airport == "BQN"] == 3) && is.na(gq("BQN", "2020Q3", "R")) })
check("E03", "E2E SJU carrier check from config (C14): US unmatched, share 60/360 every quarter 2010Q1-2012Q4; trend 2010Q1-2013Q4 written; report states C10 PARTIAL",
      nrow(cs) == 12 && all(abs(cs$unmatched_reporting_carrier_share - 60 / 360) < 1e-12) && all(cs$unmatched_codes == "US") &&
        nrow(rd("outputs/phase0b/s8_sju_trend.csv", show_col_types = FALSE)) == 16 && any(grepl("PARTIAL", readLines("outputs/phase0b/s8_report.md"))))
# Defects (blocking)
p <- bprov$local_file[bprov$period == "2014Q2"]; file_copy(p, path(tmp, "keep.rds")); wcache(readRDS(p)[-1, ], p)
r2 <- run("outputs/phase0b")                                   # same folder as the clean run E01
TABLES <- c("s8_ratio.csv", "s8_fences.csv", "s8_era_shift.csv", "s8_inconsistencies.csv", "s8_zero_seat_class_f_rows.csv",
            "s8_sju_carriers.csv", "s8_sju_carrier_summary.csv", "s8_sju_trend.csv")
ev2 <- rd("outputs/phase0b/s8_failed_run/failure_evidence.csv", show_col_types = FALSE)
check("E04", "E2E changed DB1B cache -> S8-B03 blocking FAIL; fail-closed (C15): no reconciliation table, not even the earlier run's; report FAIL; failure evidence names 2014Q2 in s8_failed_run/",
      r2$blocking_fail && r2$checks$status[r2$checks$id == "S8-B03"] == "FAIL" && !any(file_exists(path("outputs/phase0b", TABLES))) &&
        any(grepl("Verdict: FAIL", readLines("outputs/phase0b/s8_report.md"))) && any(grepl("Fail-closed", readLines("outputs/phase0b/s8_report.md"))) &&
        any(ev2$failed_check == "S8-B03" & ev2$period == "2014Q2" & ev2$issue == "cache checksum changed") &&
        !any(grepl("^S8-D", r2$checks$id)))
file_copy(path(tmp, "keep.rds"), p, overwrite = TRUE)          # byte-exact restore
r6 <- run("outputs/phase0b")
check("E06", "E2E after a failed run, a clean run in the same folder removes the failure evidence and writes all tables again",
      !r6$blocking_fail && !dir_exists("outputs/phase0b/s8_failed_run") && all(file_exists(path("outputs/phase0b", TABLES))))
# Integrity failure: a DB1C cache whose MktID prefix disagrees, re-registered in provenance so custody passes.
pc <- cprov$cache_file[cprov$period == "202601"]; file_copy(pc, path(tmp, "keepc.rds"))
dd <- readRDS(pc); dd$MktID[1] <- "202512999999"; wcache(dd, pc)
cprov2 <- cprov; cprov2$cache_md5[cprov2$period == "202601"] <- prov_md5(pc); write_csv(cprov2, "data/interim/_provenance_db1c.csv")
r7 <- run("outputs/defect_integrity")
check("E07", "E2E integrity failure (MktID prefix != reporting month, custody intact) -> S8-B02 FAIL, fail-closed, evidence written",
      r7$blocking_fail && r7$checks$status[r7$checks$id == "S8-B01"] == "PASS" && r7$checks$status[r7$checks$id == "S8-B02"] == "FAIL" &&
        !any(file_exists(path("outputs/defect_integrity", TABLES))) &&
        any(rd("outputs/defect_integrity/s8_failed_run/failure_evidence.csv", show_col_types = FALSE)$failed_check == "S8-B02"))
file_copy(path(tmp, "keepc.rds"), pc, overwrite = TRUE); write_csv(cprov, "data/interim/_provenance_db1c.csv")
f <- "data/raw/t100/T100_2019.csv"; o <- readLines(f); writeLines(o[-2], f)
r3 <- run("outputs/defect_t100"); writeLines(o, f)
writeLines("edited", cprov$raw_file[3])
r4z <- run("outputs/defect_zip", verify_raw_zips = TRUE); r4n <- run("outputs/defect_zip_default")
check("E05", "E2E T-100 file changed -> S8-B04 FAIL (fail-closed, evidence names the file); raw zip edited on disk -> S8-B01 FAIL only when re-hashed (default inherits custody, disclosed in S8-B00)",
      r3$blocking_fail && r3$checks$status[r3$checks$id == "S8-B04"] == "FAIL" && !file_exists("outputs/defect_t100/s8_ratio.csv") &&
        any(rd("outputs/defect_t100/s8_failed_run/failure_evidence.csv", show_col_types = FALSE)$period == "T100_2019.csv") &&
        r4z$blocking_fail && r4z$checks$status[r4z$checks$id == "S8-B01"] == "FAIL" && !r4n$blocking_fail &&
        grepl("NOT re-hashed", r4n$checks$detail[r4n$checks$id == "S8-B00"]))
setwd(old)

out <- bind_rows(results)
print(as.data.frame(out[, c("id", "result", "scenario")]), right = FALSE)
dir_create("tests/phase0b"); write_csv(out, "tests/phase0b/last_s8_results.csv")
cat(sprintf("\n%d/%d PASS\n", sum(out$result == "PASS"), nrow(out)))
if (any(out$result != "PASS")) quit(status = 1)
