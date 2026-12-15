# =============================================================================
# PGH · Phase 0B S5 check tests (offline, synthetic data)
# Run from the project root:   Rscript tests/phase0b/run_s5_tests.R
# Each check is shown to PASS on clean data and FAIL on a planted defect.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(glue) })
ROOT <- normalizePath(".")
for (f in c("R/functions/provenance.R", "R/functions/cpi.R", "R/functions/acquire_0b.R", "R/functions/s5_checks.R"))
  sys.source(path(ROOT, f), envir = globalenv())
if (!requireNamespace("arrow", quietly = TRUE)) {
  write_cache <- function(x, p) saveRDS(x, p); read_cache <- function(p) readRDS(p)
}
tmp <- path(tempdir(), paste0("pgh_s5_", sample.int(1e8, 1))); dir_create(tmp)
results <- list()
check <- function(id, scenario, ok, detail = "") results[[length(results) + 1]] <<-
  tibble(id, scenario, result = if (isTRUE(ok)) "PASS" else "FAIL", detail = as.character(detail))
st <- function(x, id) x$status[x$id == id]

# Synthetic T-100 rows (all character, like the real reader).
t100_row <- function(y, m, ent = "06673", car = "B6", o = "JFK", d = "SJU", os = "NY", ds = "PR",
                     cls = "F", seats = "150", pax = "120", ac = "694", cfg = "1") {
  tibble(DEPARTURES_SCHEDULED = "1", DEPARTURES_PERFORMED = "1", PAYLOAD = "0", SEATS = seats, PASSENGERS = pax,
         FREIGHT = "0", MAIL = "0", DISTANCE = "1598", RAMP_TO_RAMP = "0", AIR_TIME = "0",
         UNIQUE_CARRIER = car, UNIQUE_CARRIER_ENTITY = ent, ORIGIN_AIRPORT_ID = o, DEST_AIRPORT_ID = d,
         ORIGIN = o, DEST = d, ORIGIN_STATE_ABR = os, DEST_STATE_ABR = ds, AIRCRAFT_TYPE = ac,
         AIRCRAFT_CONFIG = cfg, YEAR = as.character(y), MONTH = as.character(m), CLASS = cls) |>
    mutate(ym = ym_index(y, m))
}

# P1 D1-a: complete / missing / partial / duplicate file
mr <- tibble(ym = ym_index(2020, 1:12), rows = 100L, file = "T100_2020.csv")
check("S01", "D1-a clean year passes all four checks", all(check_d1a(mr, ym_index(2020, 1), ym_index(2020, 12))$status == "PASS"))
r <- check_d1a(mr[-5, ], ym_index(2020, 1), ym_index(2020, 12))
check("S02", "D1-a missing month fails", st(r, "S5-T01") == "FAIL" && grepl("2020-05", r$detail[r$id == "S5-T01"]))
mr2 <- mr; mr2$rows[3] <- 40L
r <- check_d1a(mr2, ym_index(2020, 1), ym_index(2020, 12))
check("S03", "D1-a partial month (<50% of median) fails", st(r, "S5-T04") == "FAIL" && grepl("2020-03", r$detail[r$id == "S5-T04"]))
r <- check_d1a(bind_rows(mr, tibble(ym = ym_index(2020, 7), rows = 5L, file = "T100_2020b.csv")), ym_index(2020, 1), ym_index(2020, 12))
check("S04", "D1-a month in two files fails", st(r, "S5-T03") == "FAIL")
r <- check_d1a(bind_rows(mr, tibble(ym = ym_index(2021, 1), rows = 100L, file = "T100_2021.csv")), ym_index(2020, 1), ym_index(2020, 12))
check("S05", "D1-a month after the boundary fails", st(r, "S5-T02") == "FAIL")

# P2 Structure via the real file scanner
good <- bind_rows(t100_row(2020, 1), t100_row(2020, 2)) |> select(-ym)
write_csv(good, path(tmp, "T100_2020.csv"))
bad <- bind_rows(t100_row(2020, 1), t100_row(2019, 12)) |> select(-ym)
write_csv(bad, path(tmp, "T100_2021.csv"))
s_good <- scan_t100_file(path(tmp, "T100_2020.csv")); s_bad <- scan_t100_file(path(tmp, "T100_2021.csv"))
check("S06", "Structure: clean file passes; rows outside the file's year fail",
      check_structure(list(s_good))$status == "PASS" && check_structure(list(s_bad))$status == "FAIL")

# P3 D2: exact duplicate and repeated key
base <- bind_rows(t100_row(2020, 1), t100_row(2020, 1, o = "MCO", d = "SJU", os = "FL"))
check("S07", "D2 clean in-scope rows pass", all(check_d2(base)$checks$status == "PASS"))
r <- check_d2(bind_rows(base, base[1, ]))$checks
check("S08", "D2 exact duplicate row fails (T06) and also repeats key (T07)", st(r, "S5-T06") == "FAIL" && st(r, "S5-T07") == "FAIL")
r <- check_d2(bind_rows(base, mutate(base[1, ], PASSENGERS = "155")))$checks
check("S09", "D2 repeated key with different passengers fails (no summing)", st(r, "S5-T06") == "PASS" && st(r, "S5-T07") == "FAIL")

# P4 D1-b amended: gaps and A/B/C/D classification
ins <- bind_rows(
  t100_row(2020, 1), t100_row(2020, 3),                                   # gap Feb (class A: entity files other route)
  t100_row(2020, 2, o = "BOS"),                                           #   ... entity filed BOS-SJU in Feb
  t100_row(2020, 1, ent = "06830", car = "NK", o = "FLL"), t100_row(2020, 3, ent = "06830", car = "NK", o = "FLL"),
  t100_row(2020, 2, ent = "16831", car = "NK", o = "FLL"),                # gap Feb for 06830 (class B: same route other entity)
  t100_row(2020, 1, ent = "06460", car = "F9", o = "PHL"), t100_row(2020, 3, ent = "06460", car = "F9", o = "PHL"),
  t100_row(2020, 1, ent = "06725", car = "WN", o = "BWI"), t100_row(2020, 3, ent = "06725", car = "WN", o = "BWI"),
  t100_row(2020, 1, ent = "07777", car = "ZZ", o = "ORD"), t100_row(2020, 3, ent = "07777", car = "ZZ", o = "ORD"))
presence <- bind_rows(distinct(ins, UNIQUE_CARRIER, UNIQUE_CARRIER_ENTITY, ym),
                      tibble(UNIQUE_CARRIER = "F9", UNIQUE_CARRIER_ENTITY = "16461", ym = ym_index(2020, 2)),  # F9 files only under other entity (C)
                      tibble(UNIQUE_CARRIER = "WN", UNIQUE_CARRIER_ENTITY = "06725", ym = ym_index(2020, 2))) # WN files nationally (A)
svc <- service_months(ins); gaps <- list_gaps(svc); gm <- classify_gap_months(gaps, svc, presence)
cl <- setNames(substr(gm$class, 1, 1), gm$UNIQUE_CARRIER_ENTITY)
check("S10", "D1-b gaps found and classified A, B, C, D correctly",
      nrow(gaps) == 5 && cl[["06673"]] == "A" && cl[["06830"]] == "B" && cl[["06460"]] == "C" &&
        cl[["06725"]] == "A" && cl[["07777"]] == "D", paste(names(cl), cl, collapse = "; "))
r <- check_d1b_amended(gm)
check("S11", "D1-b class D month unresolved -> blocking FAIL naming the month", st(r, "S5-T09") == "FAIL" && grepl("2020-02", r$detail[2]))
check("S12", "D1-b class D month resolved by targeted re-download -> PASS", st(check_d1b_amended(gm, ym_index(2020, 2)), "S5-T09") == "PASS")
check("S13", "D1-b with only classes A-C -> PASS (no re-download required)",
      st(check_d1b_amended(filter(gm, !startsWith(class, "D"))), "S5-T09") == "PASS")
seasonal <- bind_rows(t100_row(2020, 1), t100_row(2020, 2), t100_row(2020, 3))
check("S14", "D1-b continuous service has no gaps", nrow(list_gaps(service_months(seasonal))) == 0)
cargo <- bind_rows(t100_row(2020, 1), t100_row(2020, 2, cls = "G"), t100_row(2020, 3))
check("S15", "D1-b counts only class F with seats (cargo month is a gap)", nrow(list_gaps(service_months(cargo))) == 1)

# P5 Month comparison
a <- bind_rows(t100_row(2018, 6), t100_row(2018, 6, o = "MCO", os = "FL"), t100_row(2018, 7))
check("S16", "Month comparison: identical rows in a different order -> identical", compare_month(a, a[c(2, 1, 3), ], ym_index(2018, 6))$identical)
b <- a; b$PASSENGERS[1] <- "121"
cm <- compare_month(a, b, ym_index(2018, 6))
check("S17", "Month comparison: one changed value -> not identical, counted", !cm$identical && cm$only_orig == 1 && cm$only_redl == 1)
check("S18", "Month comparison: a missing row -> not identical", !compare_month(a, a[-1, ], ym_index(2018, 6))$identical)

# P6 Benchmark parser
html <- c('<table><tr class="dataTDRight" style="x">', '\t\t\t<td align="right">2010</td><td>1</td><td>45,501,620</td><td>12,393,439</td><td>57,895,059</td>', '\t\t</tr>',
          '<tr class="dataTDRight"><td><B>2010</B></td><td><B>TOTAL</B></td><td>629,537,593</td><td>1</td><td>2</td></tr>',
          '<tr class="dataTDRight"><td>2010</td><td>2</td><td>42,440,614</td><td>1</td><td>2</td></tr></table>')
writeLines(html, path(tmp, "bm.html")); bm <- parse_data_elements(path(tmp, "bm.html"))
check("S19", "Benchmark parser: monthly rows parsed (incl. rows spanning lines), TOTAL rows ignored",
      nrow(bm) == 2 && bm$domestic[1] == 45501620 && all(bm$month == c(1, 2)))

# P7 DB1B caches
old <- setwd(tmp); dir_create("data/interim")
mk_cache <- function(y, q, dupe = FALSE, wrong_q = FALSE) {
  d <- tibble(MktID = c("1", if (dupe) "1" else "2"), Year = y, Quarter = c(q, if (wrong_q) q + 1L else q),
              Origin = "JFK", Dest = "SJU", OriginState = "NY", DestState = "PR", Passengers = 1, BulkFare = 0, MktFare = 200)
  f <- glue("data/interim/db1b_pr_{y}_Q{q}.parquet"); write_cache(d, f)
  tibble(source = "DB1B", period = glue("{y}Q{q}"), local_file = f, cache_md5 = prov_md5(f), processing_version = "0A-2", fare_col = "MktFare")
}
prov <- bind_rows(mk_cache(2011L, 1L), mk_cache(2011L, 2L))
check("S20", "DB1B caches: clean quarters pass", st(check_db1b_caches(c("2011Q1", "2011Q2"), prov), "S5-S01") == "PASS")
prov2 <- bind_rows(mk_cache(2011L, 1L, dupe = TRUE), mk_cache(2011L, 2L, wrong_q = TRUE))
r <- check_db1b_caches(c("2011Q1", "2011Q2", "2011Q3"), prov2)
check("S21", "DB1B caches: duplicate MktID, period mismatch and missing quarter all fail",
      st(r, "S5-S01") == "FAIL" && all(sapply(c("duplicate MktID", "period mismatch", "no provenance"), grepl, r$detail[1])), r$detail[1])
setwd(old)

# P8 CPI quarters
cpi_file <- path(tmp, "cpi.txt")
mk_cpi <- function(months) writeLines(c("series_id\tyear\tperiod\tvalue\tfootnote_codes",
  sprintf("CUUR0000SA0\t%s\tM%s\t%s\t", substr(months, 1, 4), substr(months, 6, 7), "300.0")), cpi_file)
all_m <- format(seq(as.Date("2010-01-01"), as.Date("2024-12-01"), by = "month"), "%Y-%m")
mk_cpi(all_m)
check("S22", "CPI: complete quarters pass", check_cpi(cpi_file, 2010L * 4L, 2024L * 4L + 3L)$status == "PASS")
mk_cpi(head(all_m, -1))
check("S23", "CPI: last quarter with two months fails", check_cpi(cpi_file, 2010L * 4L, 2024L * 4L + 3L)$status == "FAIL")

out <- bind_rows(results)
print(as.data.frame(out), right = FALSE)
dir_create("tests/phase0b"); write_csv(out, "tests/phase0b/last_s5_results.csv")
cat(sprintf("\n%d/%d PASS\n", sum(out$result == "PASS"), nrow(out)))
if (any(out$result != "PASS")) quit(status = 1)
