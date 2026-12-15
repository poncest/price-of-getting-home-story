# =============================================================================
# PGH · Phase 0B S6/S7 regression tests (offline, synthetic data)
# Run from the project root:   Rscript tests/phase0b/run_s6_s7_tests.R
# Unit tests (U) on each rule, then end-to-end runs (E) of run_s6_s7() on a
# small fake project (registered T-100 files, DB1B/DB1C caches, provenance).
# Each rule is shown to PASS on clean data and to FAIL or flag on a planted case.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
for (f in c("R/functions/provenance.R", "R/functions/acquire_0b.R", "R/functions/s5_checks.R",
            "R/functions/s6_s7.R", "R/config_phase0b.R"))
  sys.source(path(ROOT, f), envir = globalenv())
CFG <- mget(c("DB1B_FIRST_QUARTER", "DB1B_LAST_QUARTER", "DB1C_FIRST_MONTH", "DB1C_EXPECTED_LATEST",
              "T100_FIRST_MONTH", "T100_EXPECTED_LATEST"), envir = globalenv())
wcache <- function(x, p) saveRDS(x, p); rcache <- function(p) readRDS(p)   # arrow not needed offline
tmp <- path(tempdir(), paste0("pgh_s6s7_", sample.int(1e8, 1))); dir_create(tmp)
results <- list()
check <- function(id, scenario, ok, detail = "") {          # an error inside a check is a FAIL, not a crash
  ok <- tryCatch(isTRUE(ok), error = function(e) { detail <<- paste("error:", conditionMessage(e)); FALSE })
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (ok) "PASS" else "FAIL",
                                            detail = paste(as.character(detail), collapse = " "))
}

t100_row <- function(y, m, o = "JFK", d = "SJU", os = "NY", ds = "PR", cls = "F", seats = "150", pax = "120",
                     ent = "06673", car = "B6", city = "San Juan, PR") {
  tibble(DEPARTURES_SCHEDULED = "1", DEPARTURES_PERFORMED = "1", PAYLOAD = "0", SEATS = seats, PASSENGERS = pax,
         FREIGHT = "0", MAIL = "0", DISTANCE = "1598", RAMP_TO_RAMP = "0", AIR_TIME = "0",
         UNIQUE_CARRIER = car, UNIQUE_CARRIER_ENTITY = ent, ORIGIN_AIRPORT_ID = o, DEST_AIRPORT_ID = d,
         ORIGIN = o, DEST = d, DEST_CITY_NAME = city, ORIGIN_STATE_ABR = os, DEST_STATE_ABR = ds,
         AIRCRAFT_TYPE = "694", AIRCRAFT_CONFIG = "1", YEAR = as.character(y), MONTH = as.character(m), CLASS = cls) |>
    mutate(ym = ym_index(y, m))
}
svy <- function(era, per, dest, n, pax = 1, fare = 200, ok = TRUE, os = "NY", ds = "PR", origin = "JFK")
  tibble(era, period_q = per, Origin = origin, Dest = dest, OriginState = os, DestState = ds,
         Passengers = pax, fare = fare, valid_flag = ok)[rep(1, n), ]

# ---------------------------------------------------------------------------- S6
qf <- db1c_quarter_frame("2025-07", "2026-08")
check("U01", "S6 boundary: 2025Q3-2026Q2 fare quarters, 2026Q3 incomplete; moving the boundary to 2026-09 completes 2026Q3",
      identical(qf$period_q[qf$boundary_class == "fare quarter"], c("2025Q3", "2025Q4", "2026Q1", "2026Q2")) &&
        identical(qf$period_q[qf$boundary_class == INCOMPLETE_Q], "2026Q3") &&
        all(db1c_quarter_frame("2025-07", "2026-09")$boundary_class == "fare quarter"))
check("U02", "S6 boundary at the start: a first month mid-quarter makes that quarter incomplete (both ends)",
      db1c_quarter_frame("2025-08", "2026-08")$boundary_class[1] == INCOMPLETE_Q)

d1c <- tibble(MktID = c("202507000001", "202507000002", "202507000003"), RpYear = 2025L, RpQuarter = 3L, RpMonth = 7L,
              SchFlYear = c(2025L, 2025L, NA), SchFlQuarter = c(2L, 3L, NA), SchFlMonth = c(6L, 8L, NA),
              Origin = "JFK", Dest = "SJU", OriginState = "NY", DestState = "PR", Passengers = 1, MktAmount = 200, V_Yield = "0")
a <- assign_db1c_reporting_quarter(d1c, ym_index(2025, 7))
check("U03", "S6 assigns the REPORTING quarter (RpYear/RpQuarter), never the scheduled quarter",
      all(a$data$period_q == "2025Q3") && a$data$sched_q[1] == "2025Q2" && a$rpquarter_mismatch == 0 && a$month_mismatch == 0)
bad <- d1c; bad$RpQuarter[2] <- 4L; bad$RpQuarter[3] <- NA
check("U04", "S6 counts rows whose RpQuarter disagrees with RpMonth (incl. missing)",
      assign_db1c_reporting_quarter(bad, ym_index(2025, 7))$rpquarter_mismatch == 2)
bad <- d1c; bad$RpMonth[1] <- 8L
check("U05", "S6 counts rows whose reporting month differs from the file's month",
      assign_db1c_reporting_quarter(bad, ym_index(2025, 7))$month_mismatch == 1)

ms <- tibble(ym = seq(ym_index(2025, 7), ym_index(2026, 8)), source_ok = TRUE)
ms$source_ok[ms$ym == ym_index(2025, 11)] <- FALSE
qs <- db1c_quarter_status(qf, ms)
ms2 <- ms; ms2$source_ok[ms2$ym == ym_index(2026, 8)] <- FALSE
check("U06", "S6 quarter status: missing month inside the boundary -> 'missing source data'; an incomplete quarter stays 'incomplete quarter'",
      qs$status[qs$period_q == "2025Q4"] == "missing source data" && qs$status[qs$period_q == "2025Q3"] == "complete" &&
        db1c_quarter_status(qf, ms2)$status[qf$period_q == "2026Q3"] == INCOMPLETE_Q)

# U07 custody of DB1C month sources
old <- setwd(tmp); dir_create(c("data/interim", "data/raw/db1c", "decisions/evidence"))
mk_db1c_month <- function(ym_i, n = 3, reg = "decisions/evidence/acquisition_register.csv") {
  per <- sprintf("%d%02d", ym_i %/% 12L, ym_i %% 12L + 1L)
  z <- glue("data/raw/db1c/DB1C.MARKET.{per}.01JAN2027.csv.zip"); writeLines(per, z)
  register_manual(z, "DB1C", per, reg = reg)
  d <- d1c[rep(1, n), ] |> mutate(RpYear = ym_i %/% 12L, RpMonth = ym_i %% 12L + 1L, RpQuarter = (RpMonth - 1L) %/% 3L + 1L)
  cf <- glue("data/interim/db1c_pr_{per}.parquet"); wcache(d, cf)
  tibble(source = "DB1C", period = per, raw_file = as.character(z), raw_md5 = prov_md5(z), register_id = "",
         rows_total = as.character(n), rows_pr = as.character(n), reporting_months = per, mktid_duplicates = "0",
         mktid_prefix_mismatches = "0", v_yield_raw_counts = "", cache_file = as.character(cf), cache_md5 = prov_md5(cf),
         processing_version = DB1C_PROCESSING_VERSION, cached_at = "")
}
prov_c <- bind_rows(lapply(seq(ym_index(2025, 7), ym_index(2025, 9)), mk_db1c_month))
reg <- read_register("decisions/evidence/acquisition_register.csv")
ok3 <- db1c_month_sources("2025-07", "2025-09", prov_c, reg)
wcache(d1c[1, ], prov_c$cache_file[2])                       # cache altered after caching
writeLines("changed", prov_c$raw_file[3]); invisible(register_manual(prov_c$raw_file[3], "DB1C", "202509", supersede = TRUE, reg = "decisions/evidence/acquisition_register.csv"))
chk3 <- db1c_month_sources("2025-07", "2025-09", prov_c, read_register("decisions/evidence/acquisition_register.csv"))
check("U07", "S6 custody: clean months OK; changed cache and superseded raw zip -> month not available",
      all(ok3$source_ok) && identical(chk3$source_ok, c(TRUE, FALSE, FALSE)) &&
        chk3$issue[2] == "cache checksum changed" && grepl("raw zip", chk3$issue[3]), paste(chk3$issue, collapse = " | "))
writeLines("edited on disk, register not updated", prov_c$raw_file[1])
reg24 <- read_register("decisions/evidence/acquisition_register.csv")
d24 <- db1c_month_sources("2025-07", "2025-07", prov_c, reg24)
v24 <- db1c_month_sources("2025-07", "2025-07", prov_c, reg24, verify_raw_zips = TRUE)
check("U24", "C9 custody: by default a raw zip edited on disk is NOT detected here (inherited from S5, disclosed); with verify_raw_zips = TRUE it fails",
      d24$source_ok && !v24$source_ok && v24$issue == "raw zip missing or changed on disk", v24$issue)
setwd(old)

sv <- a$data |> mutate(sched_ym = c(ym_index(2025, 6), ym_index(2025, 8), NA))
r <- sched_vs_reporting(sv, "2025-07", "test")
check("U08", "S6 report: share with a different scheduled quarter, pre-start scheduled rows and missing scheduled month counted separately",
      r$passengers == 3 && r$pax_sched_quarter_differs == 1 && r$pax_sched_before_db1c_start == 1 && r$pax_sched_missing == 1 &&
        abs(r$share_sched_quarter_differs - 1 / 3) < 1e-12)

# ---------------------------------------------------------------------------- S7
mr <- tibble(ym = ym_index(2020, 1:12), rows = 100L, file = "T100_2020.csv")
mr$rows[3] <- 40L; mr <- mr[-5, ]; mr <- bind_rows(mr, tibble(ym = ym_index(2020, 7), rows = 1L, file = "x.csv"))
st <- t100_month_status(mr, ym_index(2020, 1), ym_index(2020, 12))
check("U09", "S7 T-100 month status: complete / partial / missing / duplicated",
      st$status[st$ym == ym_index(2020, 1)] == "complete" && st$status[st$ym == ym_index(2020, 3)] == "partial" &&
        st$status[st$ym == ym_index(2020, 5)] == "missing" && st$status[st$ym == ym_index(2020, 7)] == "duplicated across files")

ins <- bind_rows(
  t100_row(2012, 1, d = "AAA", city = "Newtown, PR"),                     # served only in 2012 -> qualifies
  t100_row(2024, 1), t100_row(2024, 2),
  t100_row(2024, 1, d = "CCC", cls = "G", seats = "0"),                   # cargo only
  t100_row(2024, 1, d = "DDD", seats = "0"),                              # class F, zero seats only
  t100_row(2024, 1, d = "EEE", cls = "L"),                                # charter only
  t100_row(2024, 1, o = "STT", os = "VI", d = "FFF"),                     # territory origin -> out of scope
  t100_row(2024, 1, o = "SJU", os = "PR", d = "GGG"))                     # intra-PR -> out of scope
disc <- discover_airports(t100_inbound(ins))
check("U10", "S7 discovery: qualifies on class F + seats > 0 from the mainland; cargo, zero-seat and charter-only airports listed but excluded; territory and intra-PR origins ignored",
      identical(disc$qualifying, c("AAA", "SJU")) && all(c("CCC", "DDD", "EEE") %in% disc$summary$airport) &&
        !any(c("FFF", "GGG") %in% disc$summary$airport), paste(disc$qualifying, collapse = ","))
check("U11", "S7 discovery spans the full history: an airport served only in 2012 qualifies, with first/last service month",
      with(disc$summary[disc$summary$airport == "AAA", ], qualifies && first_service_month == "2012-01" && last_service_month == "2012-01" && city == "Newtown, PR"))

g_ins <- bind_rows(t100_row(2024, 1), t100_row(2024, 4, cls = "G", seats = "0"), t100_row(2024, 7, pax = "0"),
                   t100_row(2024, 10))
mst <- tibble(ym = ym_index(2024, 1:12), status = "complete"); mst$status[11] <- "missing"
grid <- t100_service_grid(t100_inbound(g_ins), "SJU", mst, q_index(2024, 1:4))
check("U12", "S7 expected grid: service -> expected; cargo-only quarter not expected; zero-pax service expected and flagged; incomplete T-100 quarter undetermined (NA)",
      identical(grid$expected, c(TRUE, FALSE, TRUE, NA)) && grid$service_zero_passengers[3] && !grid$service_zero_passengers[1])

od <- bind_rows(
  svy("DB1B", "2024Q1", "SJU", 1, fare = 25), svy("DB1B", "2024Q1", "SJU", 1, fare = 24.99),
  svy("DB1B", "2024Q1", "SJU", 1, ok = FALSE), svy("DB1B", "2024Q1", "SJU", 1, pax = 0), svy("DB1B", "2024Q1", "SJU", 1, pax = NA),
  svy("DB1B", "2024Q1", "SJU", 1, os = "PR", ds = "NY", origin = "SJU") |> mutate(Dest = "JFK"),   # outbound
  svy("DB1B", "2024Q1", "SJU", 1, os = "VI", origin = "STT"), svy("DB1B", "2024Q1", "ZZZ", 1),     # territory origin; non-qualifying PR dest
  svy("DB1B", "2024Q1", "SJU", 1, fare = NA))
sc <- screen_survey(od, "SJU", 25)
tl <- sc$tally$records
check("U13", "S7 screens in §7 order: geography (inbound, mainland, qualifying), weight, validity, floor ($25 kept, $24.99 and missing out)",
      identical(tl, c(9L, 6L, 4L, 3L, 1L)) && nrow(sc$kept) == 1, paste(tl, collapse = ","))

eq <- tibble(era = c("DB1B", "DB1B", "DB1B", "DB1B", "DB1C", "DB1C"), q = c(q_index(2024, 1:4), q_index(2025, 3), q_index(2026, 3)),
             db1c_quarter_class = c(NA, NA, NA, NA, "complete", INCOMPLETE_Q)) |> mutate(period_q = q_label(q))
gr <- expand_grid(airport = c("SJU", "XXX"), q = eq$q) |>
  mutate(t100_complete = TRUE, service_months = 3, t100_departures = 1, t100_seats = 1, t100_passengers = 1,
         expected = !(airport == "XXX" & q == q_index(2024, 4)), service_zero_passengers = FALSE)
scr <- screen_survey(bind_rows(svy("DB1B", "2024Q1", "SJU", 100), svy("DB1B", "2024Q2", "SJU", 99),
                               svy("DB1B", "2024Q3", "SJU", 5, fare = 10),
                               svy("DB1C", "2025Q3", "SJU", 60), svy("DB1C", "2026Q3", "SJU", 500),
                               svy("DB1B", "2024Q4", "XXX", 300), svy("DB1B", "2024Q1", "XXX", 9, pax = 10)), c("SJU", "XXX"), 25)
src <- tibble(era = eq$era, period_q = eq$period_q, source_ok = eq$period_q != "2024Q4" | eq$era != "DB1B", source_issue = "")
src$source_ok[src$period_q == "2024Q4"] <- FALSE
cells <- fare_cells(gr, eq, scr, src, "test floor")
fs_ <- function(ap, per) cells$fare_status[cells$airport == ap & cells$period_q == per]
check("U14", "S7 four statuses and 'incomplete quarter' kept distinct (supported / insufficient / no eligible obs / missing source / incomplete)",
      fs_("SJU", "2024Q1") == "supported" && fs_("SJU", "2024Q2") == "insufficient sample" &&
        fs_("SJU", "2024Q3") == "no eligible fare observations" && fs_("SJU", "2024Q4") == "missing source data" &&
        fs_("SJU", "2026Q3") == INCOMPLETE_Q && !cells$in_denominator[cells$airport == "SJU" & cells$period_q == "2026Q3"])
check("U15", "S7 sample adequacy on SAMPLED passengers: 100 -> supported, 99 -> insufficient; DB1C 60 rows insufficient (expanded 150 ignored); DB1B 9 records x 10 pax = 90 sampled -> insufficient",
      fs_("SJU", "2024Q1") == "supported" && fs_("SJU", "2024Q2") == "insufficient sample" &&
        fs_("SJU", "2025Q3") == "insufficient sample" && fs_("XXX", "2024Q1") == "insufficient sample" &&
        cells$sampled_pax[cells$airport == "XXX" & cells$period_q == "2024Q1"] == 90)
check("U16", "S7 a cell without scheduled service is outside the denominator (and missing source data stays missing, not 'no eligible')",
      !cells$in_denominator[cells$airport == "XXX" & cells$period_q == "2024Q4"] && fs_("XXX", "2024Q4") == "missing source data" &&
        fs_("SJU", "2024Q3") != "missing source data")
check("U16b", "S7 no fare statistic in the cell table (counts only)", !any(grepl("fare_(mean|median|real)|mean_|median_", names(cells))))

mkc <- function(n_sup, n) tibble(airport = "SJU", era = "DB1B", period_q = q_label(seq_len(n)), in_denominator = TRUE,
                                 fare_status = c(rep("supported", n_sup), rep("insufficient sample", n - n_sup)))
extra <- tibble(airport = "SJU", era = "DB1C", period_q = c("2026Q3", "2026Q4"), in_denominator = FALSE, fare_status = c(INCOMPLETE_Q, "supported"))
c95 <- coverage_summary(bind_rows(mkc(19, 20), extra)); c90 <- coverage_summary(mkc(18, 20))
check("U17", "S7 coverage: 19/20 = 95% meets, 18/20 does not; incomplete and not-expected cells excluded from the denominator",
      c95$meets_95[c95$scope == "all eras"] && c95$expected_cells[1] == 20 && !c90$meets_95[c90$scope == "all eras"])

fbc <- bind_rows(
  tibble(airport = "BBB", era = "DB1B", q = q_index(2018, 1:4), fare_status = c("supported", rep("insufficient sample", 3)), records = 10, sampled_pax = c(150, 90, 90, 80)),
  tibble(airport = "BBB", era = "DB1B", q = q_index(2019, 1:4), fare_status = "insufficient sample", records = 5, sampled_pax = 50),
  tibble(airport = "BBB", era = "DB1B", q = q_index(2020, 1:4), fare_status = c("missing source data", rep("supported", 3)), records = 10, sampled_pax = 200),
  tibble(airport = "BBB", era = "DB1B", q = q_index(2025, 1:2), fare_status = "insufficient sample", records = 10, sampled_pax = 250),
  tibble(airport = "BBB", era = "DB1C", q = q_index(2025, 3:4), fare_status = "supported", records = 10, sampled_pax = 300)) |>
  mutate(in_denominator = TRUE, year = q %/% 4L)
eqf <- bind_rows(tibble(era = "DB1B", q = q_index(2018, 1):q_index(2025, 2), db1c_quarter_class = NA_character_),
                 tibble(era = "DB1C", q = c(q_index(2025, 3:4), q_index(2026, 1:3)), db1c_quarter_class = c(rep("complete", 4), INCOMPLETE_Q)))
fb <- annual_fallback(fbc, eqf)
g <- function(e, y) fb[fb$era == e & fb$year == y, ]
check("U18", "S7 annual fallback (C8): complete year 410 -> supported/eligible; 200 -> insufficient; missing quarter -> missing; partial era-years (2025 both eras) never supported, even above 400",
      g("DB1B", 2018)$annual_status == "supported" && g("DB1B", 2018)$sampled_pax_year == 410 && g("DB1B", 2018)$fallback_eligible &&
        g("DB1B", 2019)$annual_status == "insufficient sample" && g("DB1B", 2020)$annual_status == "missing source data" && !g("DB1B", 2020)$fallback_eligible &&
        !g("DB1B", 2025)$annual_period_complete && g("DB1B", 2025)$sample_threshold_met && !g("DB1B", 2025)$fallback_eligible &&
        g("DB1B", 2025)$annual_status == "partial era-year (not eligible)" &&
        !g("DB1C", 2025)$annual_period_complete && g("DB1C", 2025)$sample_threshold_met && !g("DB1C", 2025)$fallback_eligible &&
        !g("DB1C", 2025)$fallback_needed && g("DB1B", 2018)$fallback_needed)
yr <- function(p4) tibble(airport = "TTT", era = "DB1B", q = q_index(2016, 1:4), fare_status = "insufficient sample", records = 4,
                          sampled_pax = p4, in_denominator = TRUE, year = 2016L)
f399 <- annual_fallback(yr(c(100, 100, 100, 99)), eqf |> bind_rows(tibble(era = "DB1B", q = q_index(2016, 1:4), db1c_quarter_class = NA_character_)))
f400 <- annual_fallback(yr(c(100, 100, 100, 100)), eqf |> bind_rows(tibble(era = "DB1B", q = q_index(2016, 1:4), db1c_quarter_class = NA_character_)))
check("U21", "S7 annual threshold boundary on a complete era-year: 399 -> insufficient, not eligible; 400 -> threshold met, supported, eligible",
      f399$annual_status == "insufficient sample" && !f399$sample_threshold_met && !f399$fallback_eligible &&
        f400$annual_status == "supported" && f400$sample_threshold_met && f400$annual_period_complete && f400$fallback_eligible)
# DB1C 2026 has Q1-Q2 fare quarters and Q3 incomplete: partial, even with many passengers
f26 <- annual_fallback(tibble(airport = "TTT", era = "DB1C", q = q_index(2026, 1:2), fare_status = "supported", records = 9,
                              sampled_pax = 5000, in_denominator = TRUE, year = 2026L), eqf)
check("U22", "S7 DB1C 2026 (Q1-Q2 complete, Q3 incomplete) is a partial era-year: threshold met, not eligible",
      f26$sample_threshold_met && !f26$annual_period_complete && !f26$fallback_eligible && f26$annual_status == "partial era-year (not eligible)")

mk <- function(id, rm = 7L) tibble(MktID = id, RpYear = 2025L, RpQuarter = 3L, RpMonth = rm, SchFlYear = 2025L, SchFlQuarter = 3L,
                                   SchFlMonth = rm, Passengers = 1)
long <- c("202507123456789012345", "202507000000000001")      # longer than double precision; leading zeros
check("U23", "S6 MktID prefix compared as TEXT: long and zero-padded IDs pass; wrong prefix counted; a numeric MktID column fails",
      assign_db1c_reporting_quarter(mk(long), ym_index(2025, 7))$mktid_mismatch == 0 &&
        assign_db1c_reporting_quarter(mk(c("202508000000000001", long[2])), ym_index(2025, 7))$mktid_mismatch == 1 &&
        assign_db1c_reporting_quarter(mk(c(202507000001, 202507000002)), ym_index(2025, 7))$mktid_mismatch == 2 &&
        !assign_db1c_reporting_quarter(mk(c(202507000001, 202507000002)), ym_index(2025, 7))$mktid_is_character)

fl <- c("2024Q1" = 17, "2024Q2" = 25)
check("U19", "S7 fare floor can vary by quarter (for the D4 recompute); an undefined quarter stops the run",
      identical(floor_for(fl, c("2024Q2", "2024Q1")), c(25, 17)) && inherits(try(floor_for(fl, "2024Q3"), silent = TRUE), "try-error") &&
        nrow(screen_survey(svy("DB1B", "2024Q1", "SJU", 1, fare = 20), "SJU", fl)$kept) == 1)
codes <- c("SJU", "BQN", "PSE", "MAZ", "CPX", "VQS", "SIG", "ARE", "NRR", "PPD", "X63")
hits <- airport_literals_in(c(path(ROOT, "R/functions/s6_s7.R"), path(ROOT, "R/05_phase0b_s6_s7.R")), codes)
check("U20", "No PR airport code hardcoded in the S6/S7 code (airports come from T-100 only)", !length(hits), paste(hits, collapse = ","))

# ---------------------------------------------------------------------------- E2E
# Fake project: T-100 2024-07..2026-09; DB1B 2024Q3-2025Q2; DB1C 2025-07..2026-08.
# Airports: SJU (always), BQN (thin), NEW (appears 2026 only), CRG (cargo only).
proj <- path(tmp, "proj"); dir_create(path(proj, c("data/raw/t100", "data/raw/db1c", "data/interim", "decisions/evidence", "outputs/phase0b")))
old <- setwd(proj)
assign("DB1B_FIRST_QUARTER", "2024Q3", globalenv()); assign("DB1B_LAST_QUARTER", "2025Q2", globalenv())
assign("DB1C_FIRST_MONTH", "2025-07", globalenv()); assign("DB1C_EXPECTED_LATEST", "2026-08", globalenv())
assign("T100_FIRST_MONTH", "2024-07", globalenv()); assign("T100_EXPECTED_LATEST", "2026-09", globalenv())
REG <- "decisions/evidence/acquisition_register.csv"
months <- seq(ym_index(2024, 7), ym_index(2026, 9))
t100 <- bind_rows(lapply(months, function(m) {
  y <- m %/% 12L; mo <- m %% 12L + 1L
  bind_rows(t100_row(y, mo), t100_row(y, mo, o = "MCO", os = "FL", d = "BQN", city = "Aguadilla, PR"),
            if (y == 2026) t100_row(y, mo, o = "EWR", os = "NJ", d = "NEW", city = "New Place, PR"),
            t100_row(y, mo, o = "MIA", os = "FL", d = "CRG", cls = "G", seats = "0", city = "Cargo, PR"),
            t100_row(y, mo, o = "LAX", os = "CA", d = "SFO", ds = "CA"))
}))
for (y in 2024:2026) {
  f <- glue("data/raw/t100/T100_{y}.csv"); write_csv(select(filter(t100, YEAR == y), -ym), f)
  register_manual(f, "T100", as.character(y), reg = REG)
}
db1b_prov <- bind_rows(lapply(q_index(2024, 3):q_index(2025, 2), function(qi) {
  y <- qi %/% 4L; qq <- qi %% 4L + 1L
  d <- bind_rows(tibble(Dest = "SJU", n = 150), tibble(Dest = "BQN", n = 30)) |> uncount(n) |>
    mutate(MktID = as.character(row_number()), Year = y, Quarter = qq, Origin = "JFK", OriginState = "NY", DestState = "PR",
           Passengers = 1, BulkFare = 0, MktFare = 200)
  f <- glue("data/interim/db1b_pr_{y}_Q{qq}.parquet"); wcache(d, f)
  tibble(source = "DB1B", period = q_label(qi), local_file = as.character(f), cache_md5 = prov_md5(f), processing_version = "0A-2")
}))
write_csv(db1b_prov, "data/interim/_provenance.csv")
db1c_prov <- bind_rows(lapply(seq(ym_index(2025, 7), ym_index(2026, 8)), function(m) {
  p <- mk_db1c_month(m, n = 1, reg = REG)
  d <- bind_rows(tibble(Dest = "SJU", n = 60), tibble(Dest = "BQN", n = 10), tibble(Dest = "NEW", n = if (m >= ym_index(2026, 1)) 40 else 0)) |>
    uncount(n) |> mutate(MktID = sprintf("%d%02d%06d", m %/% 12L, m %% 12L + 1L, row_number()),
                         RpYear = m %/% 12L, RpMonth = m %% 12L + 1L, RpQuarter = (RpMonth - 1L) %/% 3L + 1L,
                         SchFlYear = RpYear, SchFlMonth = RpMonth, SchFlQuarter = RpQuarter,
                         Origin = "JFK", OriginState = "NY", DestState = "PR", Passengers = 1, MktAmount = 200,
                         V_Yield = if_else(row_number() %% 10 == 0, NA_character_, "0"))
  wcache(d, p$cache_file); p$cache_md5 <- prov_md5(p$cache_file); p
}))
write_csv(db1c_prov, "data/interim/_provenance_db1c.csv")
run <- function(out) run_s6_s7(out = out, read_fun = rcache, reg_file = REG, quiet = TRUE)
res <- run("outputs/phase0b")
cl <- read_csv("outputs/phase0b/s7_coverage_cells.csv", show_col_types = FALSE)
fs2 <- function(ap, per) cl$fare_status[cl$airport == ap & cl$period_q == per]
ex2 <- function(ap, per) cl$expected[cl$airport == ap & cl$period_q == per]
check("E01", "E2E clean fake project: all blocking checks PASS; every output file written",
      !res$blocking_fail && all(file_exists(path("outputs/phase0b", c("s6_db1c_months.csv", "s6_db1c_quarters.csv", "s6_db1c_sched_vs_reporting.csv",
        "s7_airport_discovery.csv", "s7_airport_summary.csv", "s7_fare_screen_tally.csv", "s7_coverage_cells.csv",
        "s7_coverage_summary.csv", "s7_annual_fallback.csv", "s6_s7_checks.csv", "s6_s7_report.md")))),
      paste(res$checks$id[res$checks$status == "FAIL"], collapse = ","))
check("E02", "E2E discovery from data: SJU, BQN and NEW qualify; cargo-only CRG and the mainland-only SFO row do not",
      identical(sort(unique(cl$airport)), c("BQN", "NEW", "SJU")))
check("E03", "E2E complete table: 3 airports x (4 DB1B + 5 DB1C quarters) = 27 rows, each once; 2026Q3 'incomplete quarter' for all",
      nrow(cl) == 27 && !anyDuplicated(cl[, c("airport", "era", "period_q")]) && all(cl$fare_status[cl$period_q == "2026Q3"] == INCOMPLETE_Q))
check("E04", "E2E statuses: SJU supported; BQN DB1C insufficient (27 sampled after the V_Yield screen); NEW not expected before 2026, expected and supported 2026Q1-Q2",
      all(cl$fare_status[cl$airport == "SJU" & cl$period_q != "2026Q3"] == "supported") &&
        fs2("BQN", "2025Q4") == "insufficient sample" && cl$sampled_pax[cl$airport == "BQN" & cl$period_q == "2025Q4"] == 27 &&
        !ex2("NEW", "2025Q3") && ex2("NEW", "2026Q1") && fs2("NEW", "2026Q2") == "supported")
cv <- read_csv("outputs/phase0b/s7_coverage_summary.csv", show_col_types = FALSE)
check("E05", "E2E coverage denominator = expected fare cells only (SJU 8 + BQN 8 + NEW 2 = 18; 2026Q3 and NEW pre-2026 excluded)",
      cv$expected_cells[cv$scope == "all eras"] == 18 && cv$supported[cv$scope == "all eras"] == 10)
fbf <- read_csv("outputs/phase0b/s7_annual_fallback.csv", show_col_types = FALSE)
check("E06", "E2E annual fallback for BQN: DB1B 2024 (Q3-Q4 only) is a partial era-year, 60 sampled, not eligible",
      with(fbf[fbf$airport == "BQN" & fbf$era == "DB1B" & fbf$year == 2024, ],
           annual_status == "partial era-year (not eligible)" && sampled_pax_year == 60 && !annual_period_complete && !fallback_eligible))
rep_md <- readLines("outputs/phase0b/s6_s7_report.md")
check("E07", "E2E report states PROVISIONAL, the floor used, the V_Yield condition and how raw zip custody was established (C9)",
      any(grepl("PROVISIONAL", rep_md)) && any(grepl("\\$25 nominal", rep_md)) && any(grepl("UNRESOLVED", rep_md)) &&
        any(grepl("S6-00.*inherited from S5", rep_md)))

# Defect 1: a DB1C cache altered after caching -> S6 blocking FAIL; S7 not run.
p <- db1c_prov$cache_file[db1c_prov$period == "202511"]; keep <- readRDS(p); wcache(keep[-1, ], p)
r2 <- run("outputs/defect1")
check("E08", "E2E S6 custody failure (2025-11 cache changed) -> blocking FAIL naming the month; S7 outputs not written",
      r2$blocking_fail && r2$checks$status[r2$checks$id == "S6-01"] == "FAIL" && grepl("202511", r2$checks$detail[r2$checks$id == "S6-01"]) &&
        !file_exists("outputs/defect1/s7_coverage_cells.csv") && file_exists("outputs/defect1/s6_s7_report.md"))
wcache(keep, p)
# Defect 2: a T-100 file changed after registration.
f <- "data/raw/t100/T100_2025.csv"; orig <- readLines(f); writeLines(orig[-2], f)
r3 <- run("outputs/defect2")
check("E09", "E2E T-100 file changed after registration -> S7-01 blocking FAIL",
      r3$blocking_fail && r3$checks$status[r3$checks$id == "S7-01"] == "FAIL")
writeLines(orig, f)
# Defect 3: a DB1B quarter cache removed -> expected cells 'missing source data' (blocking), not 'no eligible'.
file_move(db1b_prov$local_file[2], path(tmp, "moved.parquet"))
r4 <- run("outputs/defect3"); cl4 <- read_csv("outputs/defect3/s7_coverage_cells.csv", show_col_types = FALSE)
check("E10", "E2E DB1B quarter missing -> its expected cells 'missing source data' and S7-06 blocking FAIL",
      r4$blocking_fail && r4$checks$status[r4$checks$id == "S7-06"] == "FAIL" &&
        all(cl4$fare_status[cl4$period_q == "2024Q4"] == "missing source data"))
file_move(path(tmp, "moved.parquet"), db1b_prov$local_file[2])
# Defect 4: the 2026-08 DB1C cache is missing. 2026Q3 is an incomplete quarter, but a month inside the
# frozen boundary is still required: blocking.
p8 <- db1c_prov$cache_file[db1c_prov$period == "202608"]; file_move(p8, path(tmp, "m8.parquet"))
r5 <- run("outputs/defect4")
check("E11", "E2E DB1C 2026-08 missing -> S6-01 blocking FAIL naming 202608, although 2026Q3 is an incomplete quarter",
      r5$blocking_fail && r5$checks$status[r5$checks$id == "S6-01"] == "FAIL" && grepl("202608", r5$checks$detail[r5$checks$id == "S6-01"]))
# Defect 5: a successful run, then an S6 failure in the SAME output folder -> no stale S7 outputs remain.
file_move(path(tmp, "m8.parquet"), p8)
ok6 <- run("outputs/rerun"); had_s7 <- file_exists("outputs/rerun/s7_coverage_cells.csv")
file_move(p8, path(tmp, "m8.parquet")); bad6 <- run("outputs/rerun")
left <- path_file(dir_ls("outputs/rerun"))
check("E12", "E2E S6 failure after a successful run in the same folder: earlier S7 outputs removed; only the failing S6 outputs and report remain",
      !ok6$blocking_fail && had_s7 && bad6$blocking_fail && !any(startsWith(left, "s7_")) &&
        any(grepl("FAIL", readLines("outputs/rerun/s6_s7_report.md"))), paste(left, collapse = ","))
file_move(path(tmp, "m8.parquet"), p8)
setwd(old)
for (n in names(CFG)) assign(n, CFG[[n]], globalenv())

out <- bind_rows(results)
print(as.data.frame(out[, c("id", "result", "scenario")]), right = FALSE)
dir_create("tests/phase0b"); write_csv(out, "tests/phase0b/last_s6_s7_results.csv")
cat(sprintf("\n%d/%d PASS\n", sum(out$result == "PASS"), nrow(out)))
if (any(out$result != "PASS")) quit(status = 1)
