# =============================================================================
# PGH · Phase 0B AC02 check 5 tails diagnostic tests (offline, synthetic data only)
# Run from the project root:   Rscript tests/phase0b/run_tails_tests.R
# U1-U6: definitions T4-T7 on small frames. E1-E6: a fake project run through
# frozen S9 stages A-C with approvals, then the tails diagnostic. Never touches
# the real project (temporary directory).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
for (f in c("R/functions/provenance.R", "R/functions/cpi.R", "R/functions/acquire_0b.R", "R/functions/s5_checks.R", "R/functions/s6_s7.R",
            "R/functions/wquantile.R", "R/functions/s9.R", "R/functions/s10.R", "R/functions/tails.R", "R/config_phase0b.R")) sys.source(path(ROOT, f), envir = globalenv())
wcache <- function(x, p) saveRDS(x, p); rcache <- function(p) readRDS(p)
rd <- function(f, ...) if (file_exists(f)) readr::read_csv(f, show_col_types = FALSE, guess_max = 1e5, ...) else tibble()
tmp <- path(tempdir(), paste0("pgh_tails_", sample.int(1e8, 1))); dir_create(tmp)
results <- list()
check <- function(id, scenario, ok, detail = "") {
  ok <- tryCatch(isTRUE(ok), error = function(e) { detail <<- paste("error:", conditionMessage(e)); FALSE })
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (ok) "PASS" else "FAIL", detail = paste(as.character(detail), collapse = " "))
}
near <- function(a, b, tol = 1e-12) isTRUE(all(abs(a - b) < tol))

# ------------------------------------------------------------------ unit tests
k <- tibble(fare_real = c(100, 200, 300, 400, 1000), fare = c(90, 180, 270, 360, 900), Passengers = c(10, 40, 30, 15, 5), Origin = c("JFK", "JFK", "MCO", "EWR", "MCO"))
u <- upper_stats(k)
check("U1", "Upper tail (T4): canonical passenger-weighted quantiles (p50 = 200, p95 = 400, p99 = 1000) and the record maximum; no threshold applied",
      u$p50_real == 200 && u$p95_real == 400 && u$p99_real == 1000 && u$max_real == 1000 && u$passengers == 100 &&
        u$p95_real == wquantile(k$fare_real, k$Passengers, 0.95))
kt <- tibble(fare_real = c(500, 500, 500, 300, 700), fare = 1, Passengers = c(1, 3, 1, 1, 1), Origin = c("MCO", "JFK", "JFK", "EWR", "BOS"))
t1 <- top_records(kt, 4); t2 <- top_records(kt[c(5, 3, 1, 2, 4), ], 4)
check("U2", "Top-10 (T5): ordered by real fare desc, passengers desc, origin asc, then record order; deterministic; passenger shares of the cell",
      identical(t1$Origin, c("BOS", "JFK", "JFK", "MCO")) && identical(t1$Passengers, c(1, 3, 1, 1)) && identical(t1$rank, 1:4) &&
        identical(t1$Origin, t2$Origin) && near(t1$passenger_share[2], 3 / 7))
cc <- concentration(c("A", "A", "B", "C", NA), c(5, 1, 3, 1, 10))
check("U3", "Concentration (T6): shares over non-missing groups; top-1 0.6, top-3 1, HHI 0.46 on the 0-1 scale; missing excluded; single group HHI 1",
      cc$groups == 3 && near(cc$top1_share, 0.6) && near(cc$top3_share, 1) && near(cc$hhi, 0.36 + 0.09 + 0.01) && near(cc$share_sum, 1) &&
        concentration("X", 5)$hhi == 1 && is.na(concentration(c(NA, NA), c(1, 2))$hhi))
cells_u <- tibble(airport = c("SJU", "SJU", "BQN", "BQN", ISLAND), era = c("DB1B", "DB1C", "DB1B", "DB1B", "DB1B"), period_q = c("2015Q1", "2026Q3", "2020Q2", "2020Q3", "2015Q1"),
                  in_denominator = c(TRUE, FALSE, TRUE, FALSE, TRUE), fare_status = c("supported", INCOMPLETE_Q, "insufficient sample", "insufficient sample", "supported"))
kept_u <- bind_rows(tibble(era = "DB1B", period_q = "2015Q1", airport = "SJU", Passengers = 1, fare = 100 + 1:30, fare_real = 110 + 1:30, Origin = rep(c("JFK", "MCO", "EWR"), 10)),
                    tibble(era = "DB1B", period_q = "2015Q1", airport = "BQN", Passengers = 2, fare = 200 + 1:5, fare_real = 220 + 1:5, Origin = "MCO"),
                    tibble(era = "DB1B", period_q = "2020Q2", airport = "BQN", Passengers = 1, fare = 99, fare_real = 101, Origin = "MCO"))
pa <- tails_population_a(cells_u, kept_u)
check("U4", "Support rules (T3): statistics only for supported cells; insufficient, not-in-denominator and incomplete cells listed with their status and no statistics; V1 label; every cell listed",
      nrow(pa$upper) == 5 && identical(pa$upper$computed, c(TRUE, FALSE, FALSE, FALSE, TRUE)) && is.na(pa$upper$p95_real[3]) &&
        pa$upper$note[2] == TAILS_V1 && grepl("not supported", pa$upper$note[3]) && nrow(pa$top10) == 20)
isl <- pa$origin[pa$origin$unit == ISLAND, ]; sju <- pa$origin[pa$origin$unit == "SJU" & pa$origin$computed, ]
check("U5", "Island-wide origin concentration pools all qualifying airports (40 passengers: MCO = 20) and is labelled not route concentration; airport cells use only their own records",
      near(isl$top1_share, 20 / 40) && grepl("not route concentration", isl$population) && near(sju$top1_share, 10 / 30) && pa$upper$passengers[5] == 40)
inb_u <- tibble(DEST = c("SJU", "SJU", "SJU", "BQN", "BQN", "PSE"), UNIQUE_CARRIER = c("B6", "B6", "NK", "B6", "UA", "B6"), pax = c(60, 20, 20, 0, 0, 50),
                qualifying_row = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE), ym = ym_index(2015, 1))
ms <- tibble(ym = ym_index(2015, 1:3), status = "complete")
pb <- tails_population_b(inb_u, c("BQN", "PSE", "SJU"), ms, q_index(2015, 1), q_index(2015, 1))
g <- function(u) pb$carrier[pb$carrier$unit == u, ]
check("U6", "Carrier concentration (T7): T-100 population B labelled as such; SJU top-1 0.8, HHI 0.68; zero transported passengers and no qualifying service kept as conditions with no statistics",
      near(g("SJU")$top1_share, 0.8) && near(g("SJU")$hhi, 0.64 + 0.04) && g("BQN")$condition == "zero transported passengers" && is.na(g("BQN")$hhi) &&
        g("PSE")$condition == "no scheduled service" && near(g(ISLAND)$top1_share, 0.8) && all(grepl("not fare-eligible survey passengers", pb$carrier$population)) &&
        all(c("B6", "NK") %in% pb$carrier_shares$carrier))
ms2 <- tibble(ym = ym_index(2015, 1:2), status = "complete")
check("U7", "Carrier concentration only for quarters whose three T-100 months are complete", nrow(tails_population_b(inb_u, c("SJU"), ms2, q_index(2015, 1), q_index(2015, 1))$carrier) == 0)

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

S9ARGS <- list(out = O, read_fun = rcache, reg_file = REG)
TL <- function(...) do.call(run_tails, modifyList(list(out = O, read_fun = rcache, reg_file = REG, approvals_file = APR, s9c_archive = ARCH), list(...)))
r0 <- TL()
check("E1", "Before S9 approvals: T5-G01 blocking FAIL; fail-closed (no result tables, no manifest)",
      r0$blocking_fail && r0$checks$status[r0$checks$id == "T5-G01"] == "FAIL" && !file_exists(path(O, "tails_upper.csv")) && !file_exists(path(O, "tails_disclosure_manifest.csv")))
dir_create("decisions"); writeLines("# D7 decision (test)", "decisions/d7.md"); writeLines("# D4 decision (test)", "decisions/d4.md")
invisible(do.call(run_s9a, S9ARGS)); d7o <- rd(path(O, "s9a_decision.csv"))$rule_outcome
invisible(approve_stage("d7", if (d7o == "linear") "linear" else "geometric", "decisions/d7.md", O, APR))
invisible(do.call(run_s9b, c(S9ARGS, approvals_file = APR))); d4o <- rd(path(O, "s9b_decision.csv"))$rule_outcome
invisible(approve_stage("d4", d4o, "decisions/d4.md", O, APR)); invisible(do.call(run_s9c, c(S9ARGS, approvals_file = APR)))
dir_create(ARCH); for (f in S10_S9C_FILES) file_copy(path(O, f), path(ARCH, f), overwrite = TRUE)
h0 <- tails_frozen(O); r1 <- TL(); up <- rd(path(O, "tails_upper.csv")); oc <- rd(path(O, "tails_origin_concentration.csv")); ca <- rd(path(O, "tails_carrier_concentration.csv"))
s9c <- rd(path(ARCH, "s9c_coverage_cells.csv")); st <- function(r, id) r$checks$status[r$checks$id == id]
check("E2", "Full fake run: all blocking checks PASS (approvals, inputs, origin identity, integrity, S9 stage C reproduction, cells accounted, shares, non-interference); manifest written",
      !r1$blocking_fail && all(st(r1, c("T5-G01", "T5-I10", "T5-I11", "T5-I09", "T5-A01", "T5-A02", "T5-N01")) == "PASS") && any(grepl("^T5-I0", r1$checks$id)) &&
        !any(grepl("^S9-", r1$checks$id)) && file_exists(path(O, "tails_disclosure_manifest.csv")))
check("E3", "Every S9 stage C airport cell plus every island-wide fare quarter listed once; statistics exactly for supported cells; MAZ 2025Q2-type unsupported cells and the 2026Q3 cells carry no statistics",
      nrow(up) == nrow(s9c) + sum(up$unit == ISLAND) && sum(up$unit != ISLAND) == nrow(s9c) &&
        all(up$computed == (up$fare_status == "supported" & (up$unit == ISLAND | up$in_denominator))) && all(is.na(up$p99_real[!up$computed])) &&
        all(up$note[up$fare_status == INCOMPLETE_Q] == TAILS_V1) && !anyDuplicated(up[, c("unit", "era", "period_q")]))
cl <- cpi_lookup(cpi_methods(read_bls_cpi("data/raw/cpi/CUUR0000SA0_2026-12-11.txt")), read_approvals(APR)$decision[1])
odb <- bind_rows(lapply(bprov$local_file, function(f) readRDS(f))) |>
  transmute(era = "DB1B", period_q = sprintf("%dQ%d", Year, Quarter), Origin, Dest, OriginState, DestState, Passengers, fare = MktFare, valid_flag = BulkFare %in% 0)
kx <- screen_rule(odb, c("BQN", "MAZ", "SJU"), d4o, cl)$kept |> filter(airport == "SJU", period_q == "2015Q3")
r15 <- up[up$unit == "SJU" & up$period_q == "2015Q3", ]
check("E4", "Independent recomputation: SJU 2015Q3 p95, p99 and maximum equal wquantile() on the screen_rule() records",
      near(r15$p95_real, wquantile(kx$fare_real, kx$Passengers, 0.95), 1e-9) && near(r15$p99_real, wquantile(kx$fare_real, kx$Passengers, 0.99), 1e-9) && near(r15$max_real, max(kx$fare_real), 1e-9))
check("E5", "Populations distinct: origin file labelled fare-eligible survey passengers (island-wide: not route concentration); carrier file labelled T-100 nonstop passengers, quarters 2010Q1-2026Q3 complete; carrier codes only in the RESTRICTED shares file",
      all(grepl("fare-eligible survey passengers", oc$population[oc$computed])) && all(grepl("not route concentration", oc$population[oc$unit == ISLAND & oc$computed])) &&
        all(grepl("^T-100", ca$population)) && "2026Q3" %in% ca$period_q && "2010Q1" %in% ca$period_q &&
        !any(grepl("B6", unlist(lapply(path(O, TAILS_ELIGIBLE), function(f) if (file_exists(f)) readLines(f) else character())))))
man <- rd(path(O, "tails_disclosure_manifest.csv"))
check("E6", "Disclosure and non-interference: every value file RESTRICTED; no restricted rendering in eligible files or the console; no decimal number in the report; frozen files unchanged; only tails_* written",
      all(startsWith(man$classification[man$file %in% TAILS_RESTRICTED], "RESTRICTED")) && setequal(man$file, names(TAILS_DISCLOSURE)) &&
        sum(leak_scan_files(path(O, TAILS_ELIGIBLE), tails_tokens(O))$hits) == 0 && length(leak_scan_text(r1$console, tails_tokens(O))) == 0 &&
        length(decimal_tokens(readLines(path(O, "tails_report.md")))) == 0 && identical(tails_frozen(O), h0) &&
        all(grepl("^tails_", path_file(setdiff(dir_ls(O), names(h0))))))
x <- read_csv(path(ARCH, "s9c_coverage_cells.csv"), col_types = cols(.default = "c"), show_col_types = FALSE); x0 <- x
x$sampled_pax[which(x$fare_status == "supported")[1]] <- "1"; write_csv(x, path(ARCH, "s9c_coverage_cells.csv"), na = "")
r2 <- TL(); write_csv(x0, path(ARCH, "s9c_coverage_cells.csv"), na = "")
r3 <- TL(.test_kept_hook = function(k) { k$fare_real[1] <- NA_real_; k })
check("E7", "Fail-closed: S9 stage C not reproduced (T5-I09) and a non-finite real fare (source integrity, T5-I11) each block with no result tables",
      r2$blocking_fail && st(r2, "T5-I09") == "FAIL" && r3$blocking_fail && st(r3, "T5-I11") == "FAIL" && !file_exists(path(O, "tails_upper.csv")))
setwd(old)

out <- bind_rows(results)
print(as.data.frame(out[, c("id", "result", "scenario")]), right = FALSE)
if (any(out$result != "PASS")) print(as.data.frame(out[out$result != "PASS", c("id", "detail")]), right = FALSE)
dir_create("tests/phase0b"); write_csv(out, "tests/phase0b/last_tails_results.csv")
cat(sprintf("\n%d/%d PASS\n", sum(out$result == "PASS"), nrow(out)))
if (any(out$result != "PASS")) quit(status = 1)
