# =============================================================================
# PGH · Phase 0B S9 (D7 -> D4 -> C6) regression tests (offline, synthetic data)
# Run from the project root:   Rscript tests/phase0b/run_s9_tests.R
# S9-01..S9-26: rules of D7, D4, C6 and C18–C26 on small frames and on a fake
# project run through all three stages with the approval gates.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
for (f in c("R/functions/provenance.R", "R/functions/cpi.R", "R/functions/acquire_0b.R", "R/functions/s5_checks.R",
            "R/functions/s6_s7.R", "R/functions/wquantile.R", "R/functions/s9.R", "R/config_phase0b.R"))
  sys.source(path(ROOT, f), envir = globalenv())
wcache <- function(x, p) saveRDS(x, p); rcache <- function(p) readRDS(p)
rd <- function(f, ...) if (file_exists(f)) readr::read_csv(f, show_col_types = FALSE, ...) else tibble()
tmp <- path(tempdir(), paste0("pgh_s9_", sample.int(1e8, 1))); dir_create(tmp)
results <- list()
check <- function(id, scenario, ok, detail = "") {
  ok <- tryCatch(isTRUE(ok), error = function(e) { detail <<- paste("error:", conditionMessage(e)); FALSE })
  results[[length(results) + 1]] <<- tibble(id, scenario, result = if (ok) "PASS" else "FAIL", detail = paste(as.character(detail), collapse = " "))
}
near <- function(a, b, tol = 1e-9) isTRUE(all(abs(a - b) < tol))

# ------------------------------------------------------------------ CPI (D7)
mk_cpi_file <- function(f, last = "2026-08", drop = "2025-10") {
  ms <- seq(as.Date("2009-01-01"), as.Date(paste0(last, "-01")), by = "month")
  v <- 220 * 1.0025^(seq_along(ms) - 1)
  keep <- !(format(ms, "%Y-%m") %in% drop)
  writeLines(c("series_id\tyear\tperiod\tvalue\tfootnote_codes",
               sprintf("CUUR0000SA0\t%s\tM%s\t%.3f\t", format(ms[keep], "%Y"), format(ms[keep], "%m"), v[keep])), f)
  setNames(v, format(ms, "%Y-%m"))
}
vals <- round(mk_cpi_file(path(tmp, "cpi.txt")), 3)   # the file stores three decimals
cm <- cpi_methods(read_bls_cpi(path(tmp, "cpi.txt")))
mo <- function(meth, ym) cm$monthly[[paste0("cpi_", meth)]][format(cm$monthly$date, "%Y-%m") == ym]
dq <- cm$q |> filter(cpi_q_linear != cpi_q_geometric)
lin0 <- process_cpi(read_bls_cpi(path(tmp, "cpi.txt")), as.Date("2010-01-01"), 2024)$monthly
check("S9-01", "D7 CPI (base = 2024 average): geometric Oct-2025 = sqrt(Sep x Nov) exactly (BLS); linear = the unchanged 0A-5 process_cpi value (time-weighted Sep + (Nov - Sep) x 30/61); only Oct imputed; only 2025Q4 differs; 2024 base identical",
      near(mo("geometric", "2025-10"), sqrt(vals[["2025-09"]] * vals[["2025-11"]]), 1e-9) &&
        near(mo("linear", "2025-10"), lin0$cpi[format(lin0$date, "%Y-%m") == "2025-10"], 1e-12) &&
        near(mo("linear", "2025-10"), vals[["2025-09"]] + (vals[["2025-11"]] - vals[["2025-09"]]) * 30 / 61, 1e-9) &&
        identical(cm$imputed_months, "2025-10") && identical(dq$period_q, "2025Q4") && near(cm$base[["linear"]], cm$base[["geometric"]], 1e-12) &&
        near(cm$base[["linear"]], mean(vals[startsWith(names(vals), "2024-")]), 1e-9))           # base = 2024 average (rule: constant 2024 dollars)

# Synthetic cells for D7 (median_real given directly)
cells_d7 <- function(m3, m4, m1) tibble(airport = "SJU", era = "DB1C", period_q = c("2025Q3", "2025Q4", "2026Q1"),
                                        in_denominator = TRUE, fare_status = "supported", median_real = c(m3, m4, m1))
cm_stub <- list(q = tibble(period_q = c("2025Q3", "2025Q4", "2026Q1"), imputed = c(FALSE, TRUE, FALSE),
                           cpi_q_linear = c(320, 322, 324), cpi_q_geometric = c(320, 321.99, 324)), base = c(linear = 310, geometric = 310))
eq_c <- tibble(era = "DB1C", q = q_index(2025, 3):q_index(2026, 2), db1c_quarter_class = "complete") |> mutate(period_q = q_label(q))
pr <- change_pairs(eq_c)
d1 <- d7_compare(cells_d7(300, 312.49, 300), cells_d7(300, 312.51, 300), pr, cm_stub)
d2 <- d7_compare(cells_d7(300, 300, 300), cells_d7(300, 301, 300), pr, cm_stub)
d3 <- d7_compare(cells_d7(300, 300, 300), cells_d7(300, 300.99, 300), pr, cm_stub)
check("S9-02", "D7 materiality on unrounded values: $1.00 material, $0.99 not; 312.49 vs 312.51 is a rounding flip, reported, not material",
      !d1$decision$material && d1$levels$rounding_flip_whole_dollar && d1$decision$rounding_flips >= 1 &&
        d2$levels$material && !d3$levels$material)
d4c <- d7_compare(cells_d7(300, 303, 300), cells_d7(300, 306, 300), pr, cm_stub)
check("S9-03", "D7 change materiality: 1 pp difference in the 2025Q3->Q4 change is material; outcome 'geometric only after the error check'",
      any(d4c$changes$material) && d4c$decision$material && grepl("^geometric \\(only after", d4c$decision$rule_outcome) &&
        all(c("2025Q3", "2025Q4") %in% c(d4c$changes$p1, d4c$changes$p2)))

# ------------------------------------------------------------------ floors
cpi_s <- list(q = c("2010Q1" = 220, "2024Q1" = 330, "2025Q4" = 345), base = 330)
od <- tibble(era = "DB1B", period_q = c("2010Q1", "2010Q1", "2010Q1", "2024Q1", "2024Q1", "2025Q4", "2025Q4", "2010Q1"),
             Origin = "JFK", Dest = "SJU", OriginState = "NY", DestState = "PR", Passengers = 1,
             fare = c(16.5, 16.67, 24.99, 24.99, 25, 26.13, 26.14, 0), valid_flag = TRUE)
k <- function(rule) screen_rule(od, "SJU", rule, cpi_s)$kept$fare
check("S9-04", "Floors: A1 = 25 x CPI_q / CPI_2024 (2010Q1 = 16.67, 2025Q4 = 26.136); nominal keeps 25, drops 24.99; A2 keeps any fare > 0, drops $0",
      near(a1_floor(cpi_s, "2010Q1"), 25 * 220 / 330) && identical(k("a1"), c(16.67, 24.99, 25, 26.14)) &&
        identical(k("nominal25"), c(25, 26.13, 26.14)) && !(0 %in% k("a2")) && length(k("a2")) == 7)

# ------------------------------------------------------------------ canonical weighted median (C21)
src <- readLines(path(ROOT, "R/00_phase0a_spike.R")); i <- grep("^wquantile <- function", src)
env0 <- new.env(); eval(parse(text = src[i:(i + 6)]), envir = env0)
set.seed(1); x <- round(runif(200, 20, 600), 2); w <- sample(1:9, 200, TRUE); x[1:20] <- 150   # ties and repeats
same <- all(vapply(c(0.1, 0.25, 0.5, 0.75, 0.9), function(p) identical(wquantile(x, w, p), env0$wquantile(x, w, p)), logical(1)))
check("S9-05", "Canonical wquantile identical to Phase 0A source (ties, repeats, unequal weights, unsorted); exact 50% boundary picks the lower value; NA and zero weights dropped",
      same && wmedian(c(30, 10, 20, 40), c(1, 1, 1, 1)) == 20 && wmedian(c(10, 20), c(1, 1)) == 10 && wmedian(c(10, 20), c(1, 2)) == 20 &&
        wmedian(c(10, 20, NA, 5), c(1, 1, 1, 0)) == 10 && wmedian_sorted(c(5, 10, 20), c(0, 1, 1)) == 10)

# ------------------------------------------------------------------ bootstrap (C22, C23)
kk <- "SJU|DB1B|2015Q1|nominal25"; dr <- boot_draws(200, kk, reps = 50)
opt <- boot_run(x, w, kk, 50, "optimized"); ref <- boot_run(x, w, kk, 50, "reference")
check("S9-21", "Optimized bootstrap = reference implementation for identical draws (unequal weights, ties); both = medians of the drawn records",
      identical(opt, ref) && identical(ref, apply(dr, 1, function(idx) wquantile(x[idx], w[idx], 0.5))))
k1 <- cell_key("SJU", "DB1B", "2015Q1", "nominal25"); k2 <- cell_key("BQN", "DB1B", "2015Q1", "nominal25")
a_first <- list(boot_draws(50, k1, 20), boot_draws(50, k2, 20)); b_first <- list(boot_draws(50, k2, 20), boot_draws(50, k1, 20))
set.seed(99); r_before <- runif(1); set.seed(99); invisible(boot_draws(10, k1, 5)); r_after <- runif(1)
check("S9-22", "Cell-level streams: same draws whatever the processing order; streams differ between cells; global RNG state untouched",
      identical(a_first[[1]], b_first[[2]]) && identical(a_first[[2]], b_first[[1]]) && !identical(a_first[[1]], a_first[[2]]) && r_before == r_after)
check("S9-06", "Equal-probability draws: replicates identical whatever the weights; 1,000 replicates by default; n draws each",
      identical(dim(boot_draws(7, "k")), c(1000L, 7L)) && length(boot_run(x, w, "k")) == 1000 &&
        identical(boot_draws(200, kk, 50), dr) &&
        identical(boot_run(x, rep(1, 200), kk, 50), apply(dr, 1, function(idx) wquantile(x[idx], rep(1, 200)[idx], 0.5))))

# ------------------------------------------------------------------ D4 comparisons (C20, C26)
eqb <- tibble(era = "DB1B", q = q_index(2015, 1):q_index(2016, 2), db1c_quarter_class = NA_character_) |> mutate(period_q = q_label(q))
pairs_b <- change_pairs(eqb)
mkcells <- function(meds, status = rep("supported", length(meds)), ap = "SJU")
  tibble(airport = ap, era = "DB1B", period_q = eqb$period_q, in_denominator = TRUE, fare_status = status,
         sampled_pax = 500, median_real = ifelse(status == "supported", meds, NA_real_))
ci_excl <- function(...) c(0.01, 0.05); ci_incl <- function(...) c(-0.01, 0.05)
base <- mkcells(c(100, 110, 100, 100, 100, 100))
alt_rev <- mkcells(c(100, 95, 100, 100, 100, 100)); alt_zero <- mkcells(c(100, 100, 100, 100, 100, 100))
r1 <- compare_rule(base, alt_rev, NULL, pairs_b, "a1", ci_excl); r2 <- compare_rule(base, alt_rev, NULL, pairs_b, "a1", ci_incl)
r3 <- compare_rule(base, alt_zero, NULL, pairs_b, "a1", ci_excl)
pq <- function(r, a, b) r$changes[r$changes$p1 == a & r$changes$p2 == b, ]
check("S9-07", "Reversal = strictly opposite signs AND baseline interval excludes 0 (+10% -> -5%: reversal with CI [1%, 5%], not with CI [-1%, 5%])",
      pq(r1, "2015Q1", "2015Q2")$reversal && !pq(r2, "2015Q1", "2015Q2")$reversal && r1$criteria$b_reversals >= 1)
check("S9-17", "Exact-zero alternative change = neutralization, not reversal; baseline zero never a reversal; still material under (c) when >= 1 pp",
      pq(r3, "2015Q1", "2015Q2")$sign_relation == "neutralization" && !pq(r3, "2015Q1", "2015Q2")$reversal &&
        pq(r3, "2015Q1", "2015Q2")$change_material && r3$criteria$b_reversals == 0 && r3$criteria$neutralizations >= 1 &&
        all(!pq(r1, "2015Q3", "2015Q4")$reversal) && pq(r1, "2015Q3", "2015Q4")$sign_relation == "baseline zero (never a reversal)")
check("S9-08", "Change pairs within one era only: consecutive and one year apart; no 2025Q2->Q3 or 2024Q3->2025Q3; DB1C has Q3->Q4->Q1->Q2 and no year-apart pair",
      { pp <- change_pairs(bind_rows(tibble(era = "DB1B", q = q_index(2024, 1):q_index(2025, 2), db1c_quarter_class = NA_character_),
                                     tibble(era = "DB1C", q = c(q_index(2025, 3):q_index(2026, 3)), db1c_quarter_class = c(rep("complete", 4), INCOMPLETE_Q))) |>
                             mutate(period_q = q_label(q)))
        !any(pp$p1 == "2025Q2" & pp$p2 == "2025Q3") && !any(pp$p1 == "2024Q3" & pp$p2 == "2025Q3") && !any(pp$p2 == "2026Q3") &&
          all(c("2025Q3>2025Q4", "2025Q4>2026Q1", "2026Q1>2026Q2") %in% paste(pp$p1, pp$p2, sep = ">")) &&
          !any(pp$era == "DB1C" & pp$type != "consecutive") && any(pp$type == "same quarter, one year apart" & pp$era == "DB1B") })
gap <- compare_rule(mkcells(c(100, 110, 120, 100, 100, 100), c("supported", "insufficient sample", rep("supported", 4))),
                    mkcells(c(100, 110, 120, 100, 100, 100), c("supported", "insufficient sample", rep("supported", 4))), NULL, pairs_b, "a1", ci_excl)$changes
check("S9-08b", "Consecutive = consecutive CALENDAR quarters: an unsupported 2015Q2 removes 2015Q1->Q2 and Q2->Q3 and never creates a bridged 2015Q1->Q3 pair",
      !any(gap$p1 == "2015Q1" & gap$p2 == "2015Q3") && !any(gap$p2 == "2015Q2" | gap$p1 == "2015Q2") && all(gap$q2 - gap$q1 %in% c(1L, 4L)))
b_ins <- mkcells(c(100, 100, 100, 100, 100, 100), c("insufficient sample", rep("supported", 5)))
a_sup <- mkcells(c(100, 100, 100, 100, 100, 100))
r4 <- compare_rule(b_ins, a_sup, NULL, pairs_b, "a1", ci_excl)
check("S9-09", "(a) A status change in a cell NOT supported at baseline counts (all expected cells evaluated)",
      r4$criteria$a_status_changes == 1 && r4$criteria$material)
check("S9-19", "Different support status: the changed cell's median is never used; its pairs are excluded from (b)/(c)",
      is.na(r4$cells$diff_rel[r4$cells$period_q == "2015Q1"]) && !any(r4$changes$p1 == "2015Q1" | r4$changes$p2 == "2015Q1"))
lv <- function(f) compare_rule(mkcells(rep(200, 6)), mkcells(c(200 * f, rep(200, 5))), NULL, pairs_b, "a1", ci_excl)
ch <- function(m2) compare_rule(mkcells(c(100, 110, 100, 100, 100, 100)), mkcells(c(100, m2, 100, 100, 100, 100)), NULL, pairs_b, "a1", ci_excl)$changes |>
  filter(p1 == "2015Q1", p2 == "2015Q2")
check("S9-10", "(c) boundaries on unrounded values: 1.00% level material, 0.99% not; 1.00 pp change material, 0.99 pp not",
      lv(1.01)$criteria$c_level == 1 && lv(1.0099)$criteria$c_level == 0 && ch(111)$change_material && !ch(110.99)$change_material)
# Guard boundaries (C27): exactly at, 1e-10 below (guard-dependent), 1e-6 below and 1e-6 above the threshold.
lvx <- function(d) compare_rule(mkcells(rep(1, 6)), mkcells(c(1 + d, rep(1, 5))), NULL, pairs_b, "a1", ci_excl)$cells[1, ]
at <- lvx(0.01); b10 <- lvx(0.01 - 1e-10); b6 <- lvx(0.01 - 1e-6); a6 <- lvx(0.01 + 1e-6)
d7x <- function(d) d7_compare(cells_d7(300, 300, 300), cells_d7(300, 300 + d, 300), pr, cm_stub)$levels
check("S9-10b", "Floating guard (units: fraction for D4 levels/changes, dollars for D7): at threshold material; 1e-10 below material AND flagged tolerance-dependent; 1e-6 below not; 1e-6 above material, not dependent; same for D7 $1",
      at$level_material && b10$level_material && b10$level_tolerance_dependent && !b6$level_material && a6$level_material && !a6$level_tolerance_dependent &&
        d7x(1)$material && d7x(1 - 1e-10)$tolerance_dependent && !d7x(1 - 1e-6)$material && d7x(1 + 1e-6)$material && !d7x(1 + 1e-6)$tolerance_dependent)
none <- compare_rule(mkcells(rep(200, 6)), mkcells(rep(200, 6)), NULL, pairs_b, "a1", ci_excl)$criteria
a2m <- compare_rule(mkcells(rep(200, 6)), mkcells(rep(230, 6)), NULL, pairs_b, "a2", ci_excl)$criteria
check("S9-11", "Decision: nothing material -> nominal25; (a), (b) or (c) alone -> A1",
      d4_decision(bind_rows(none, mutate(none, rule = "a2")))$rule_outcome == "nominal25" &&
        d4_decision(bind_rows(r4$criteria, mutate(none, rule = "a2")))$rule_outcome == "a1" &&
        d4_decision(bind_rows(r1$criteria, mutate(none, rule = "a2")))$rule_outcome == "a1" &&
        d4_decision(bind_rows(lv(1.02)$criteria, mutate(none, rule = "a2")))$rule_outcome == "a1")
check("S9-18", "A2 material but A1 not -> $25 nominal stays primary (A2 never decides)",
      a2m$material && d4_decision(bind_rows(none, a2m))$rule_outcome == "nominal25")
check("S9-12", "Always-reported summaries present when nothing is material (0 changes, max/median differences = 0)",
      !none$material && none$a_status_changes == 0 && none$max_abs_diff_pct == 0 && none$median_abs_diff_dollars == 0 && none$cells_compared == 6)

# D7 processing-error check cannot be bypassed (C28)
o27 <- path(tmp, "o27"); dir_create(o27); a27 <- path(tmp, "a27.csv")
for (f in STAGE_RESULTS$d7) write_csv(tibble(x = f), path(o27, f))
write_csv(tibble(material = TRUE, rule_outcome = "geometric (only after the processing-error check, D7 step 2)"), path(o27, "s9a_decision.csv"))
writeLines(c("# D7 decision", "Material; geometric adopted."), path(tmp, "rec_no_check.md"))
writeLines(c("# D7 decision", "Processing-error check: no error found (inputs, interpolation code, base period re-verified)"), path(tmp, "rec_check.md"))
x1 <- approve_stage("d7", "geometric", path(tmp, "rec_no_check.md"), o27, a27); x2 <- approve_stage("d7", "linear", path(tmp, "rec_check.md"), o27, a27)
x3 <- approve_stage("d7", "geometric", path(tmp, "rec_check.md"), o27, a27)
check("S9-27", "D7 material: 'geometric' refused unless the decision record documents the processing-error check; 'linear' refused; with the check line it is accepted",
      !x1$ok && grepl("processing-error check", x1$msg) && !x2$ok && x3$ok)

# ------------------------------------------------------------------ disclosure (C18)
rf <- release_filter(c("x/s9b_cells.csv", "x/s9a_levels.csv", "x/s9c_coverage_summary.csv", "x/s9b_decision.csv", "x/unknown.csv"))
check("S9-26", "Release filter: RESTRICTED (fare levels, differences) and unknown files refused; 'eligible after review' allowed; differences classified RESTRICTED",
      identical(rf$allowed, c(FALSE, FALSE, TRUE, TRUE, FALSE)) && startsWith(DISCLOSURE[["s9a_changes.csv"]], "RESTRICTED") &&
        startsWith(DISCLOSURE[["s9b_criteria.csv"]], "RESTRICTED"))

# ------------------------------------------------------------------ end to end (fake project)
proj <- path(tmp, "proj"); dir_create(path(proj, c("data/raw/t100", "data/raw/db1c", "data/raw/cpi", "data/interim", "decisions/evidence", "outputs/phase0b")))
old <- setwd(proj); REG <- "decisions/evidence/acquisition_register.csv"; APR <- "decisions/evidence/s9_stage_approvals.csv"
t100_row <- function(y, m, o = "JFK", d = "SJU", os = "NY", pax = "100", cls = "F", seats = "150", city = "San Juan, PR")
  tibble(DEPARTURES_SCHEDULED = "1", DEPARTURES_PERFORMED = "1", PAYLOAD = "0", SEATS = seats, PASSENGERS = pax, FREIGHT = "0", MAIL = "0",
         DISTANCE = "1598", RAMP_TO_RAMP = "0", AIR_TIME = "0", UNIQUE_CARRIER = "B6", UNIQUE_CARRIER_ENTITY = "06673",
         ORIGIN_AIRPORT_ID = o, DEST_AIRPORT_ID = d, ORIGIN = o, DEST = d, DEST_CITY_NAME = city, ORIGIN_STATE_ABR = os, DEST_STATE_ABR = "PR",
         AIRCRAFT_TYPE = "694", AIRCRAFT_CONFIG = "1", YEAR = as.character(y), MONTH = as.character(m), CLASS = cls)
t100 <- bind_rows(lapply(seq(ym_index(2010, 1), ym_index(2026, 9)), function(m) {
  y <- m %/% 12L; mo <- m %% 12L + 1L
  bind_rows(t100_row(y, mo), t100_row(y, mo, o = "MCO", os = "FL", d = "BQN", pax = "50", city = "Aguadilla, PR"))
}))
for (y in 2010:2026) { f <- glue("data/raw/t100/T100_{y}.csv"); write_csv(filter(t100, YEAR == y), f); invisible(register_manual(f, "T100", as.character(y), reg = REG)) }
mk_cpi_file("data/raw/cpi/CUUR0000SA0_2026-12-11.txt"); invisible(register_manual("data/raw/cpi/CUUR0000SA0_2026-12-11.txt", "CPI", "2010-01+", reg = REG))
fares <- function(n, qi) 60 + ((seq_len(n) * 37 + qi * 11) %% 340) + if (n > 3) c(rep(0, n - 3), -60 + 20 - c(0, 1, 2)) else 0   # a few $18-20 fares (A1-sensitive)
bprov <- bind_rows(lapply(seq(q_index(2010, 1), q_index(2025, 2)), function(qi) {
  y <- qi %/% 4L; qq <- qi %% 4L + 1L
  d <- bind_rows(tibble(Dest = "SJU", MktFare = fares(150, qi)), tibble(Dest = "BQN", MktFare = fares(30, qi))) |>
    mutate(MktID = as.character(row_number()), Year = y, Quarter = qq, Origin = "JFK", OriginState = "NY", DestState = "PR", Passengers = 1, BulkFare = 0, RPCarrier = "B6")
  f <- glue("data/interim/db1b_pr_{y}_Q{qq}.parquet"); wcache(d, f)
  tibble(source = "DB1B", period = q_label(qi), local_file = as.character(f), cache_md5 = prov_md5(f), processing_version = "0A-2")
}))
write_csv(bprov, "data/interim/_provenance.csv")
cprov <- bind_rows(lapply(seq(ym_index(2025, 7), ym_index(2026, 8)), function(m) {
  per <- sprintf("%d%02d", m %/% 12L, m %% 12L + 1L)
  z <- glue("data/raw/db1c/DB1C.MARKET.{per}.01JAN2027.csv.zip"); writeLines(per, z); invisible(register_manual(z, "DB1C", per, reg = REG))
  d <- bind_rows(tibble(Dest = "SJU", MktAmount = fares(60, m)), tibble(Dest = "BQN", MktAmount = fares(20, m))) |>
    mutate(MktID = sprintf("%s%06d", per, row_number()), RpYear = m %/% 12L, RpMonth = m %% 12L + 1L, RpQuarter = (RpMonth - 1L) %/% 3L + 1L,
           SchFlYear = RpYear, SchFlMonth = RpMonth, SchFlQuarter = RpQuarter, Origin = "JFK", OriginState = "NY", DestState = "PR",
           Passengers = 1, V_Yield = if_else(row_number() %% 10 == 0, NA_character_, "0"))
  cf <- glue("data/interim/db1c_pr_{per}.parquet"); wcache(d, cf)
  tibble(source = "DB1C", period = per, raw_file = as.character(z), raw_md5 = prov_md5(z), register_id = "", rows_total = "1", rows_pr = "1",
         reporting_months = per, mktid_duplicates = "0", mktid_prefix_mismatches = "0", v_yield_raw_counts = "", cache_file = as.character(cf),
         cache_md5 = prov_md5(cf), processing_version = DB1C_PROCESSING_VERSION, cached_at = "")
}))
write_csv(cprov, "data/interim/_provenance_db1c.csv")
O <- "outputs/phase0b"; ARGS <- list(out = O, read_fun = rcache, reg_file = REG)
A <- function() do.call(run_s9a, ARGS)
B <- function() do.call(run_s9b, c(ARGS, approvals_file = APR))
C <- function() do.call(run_s9c, c(ARGS, approvals_file = APR))
writeLines("# D7 decision (test)", "decisions/d7.md"); writeLines("# D4 decision (test)", "decisions/d4.md")
dir_create("decisions/evidence/archive_s9"); writeLines("archived", "decisions/evidence/archive_s9/keep.txt")

ra <- A(); dec7 <- rd(path(O, "s9a_decision.csv"))
check("S9-03b", "D7 includes the island-wide pooled unit (existing D5/H4 unit) for 2025Q4 and its within-era changes",
      "ISLAND-WIDE" %in% rd(path(O, "s9a_levels.csv"))$airport && "ISLAND-WIDE" %in% rd(path(O, "s9a_changes.csv"))$airport)
check("E01", "Stage A runs on the fake project: PASS; 2025Q4 compared; result, disclosure and report files written",
      !ra$blocking_fail && nrow(rd(path(O, "s9a_levels.csv"))) >= 1 && file_exists(path(O, "s9a_disclosure_manifest.csv")) && nrow(dec7) == 1)
rb0 <- B()
check("S9-23", "Stage B without a valid D7 approval: blocking FAIL (gate), fail-closed (no s9b result tables)",
      rb0$blocking_fail && rb0$checks$status[rb0$checks$id == "S9-G01"] == "FAIL" && !file_exists(path(O, "s9b_cells.csv")))
wrong7 <- if (dec7$rule_outcome == "linear") "geometric" else "linear"; right7 <- if (dec7$rule_outcome == "linear") "linear" else "geometric"
ap_bad <- approve_stage("d7", wrong7, "decisions/d7.md", O, APR); ap_nor <- approve_stage("d7", right7, "decisions/missing.md", O, APR)
ap_ok <- approve_stage("d7", right7, "decisions/d7.md", O, APR)
check("E02", "Approve D7: a decision that contradicts the preregistered outcome is refused; a missing decision record is refused; the correct one is recorded (append-only)",
      !ap_bad$ok && grepl("preregistered rule", ap_bad$msg) && !ap_nor$ok && ap_ok$ok && nrow(read_approvals(APR)) == 1)
rb <- B(); dec4 <- rd(path(O, "s9b_decision.csv")); val <- rd(path(O, "s9b_db1c_validity.csv"))
check("E03", "Stage B with the D7 approval: PASS; uses the approved CPI method; A1 and A2 compared; decision written",
      !rb$blocking_fail && dec4$cpi_method == right7 && nrow(rd(path(O, "s9b_criteria.csv"))) == 2 && dec4$rule_outcome %in% c("nominal25", "a1"))
check("S9-19b", "Stage B results never carry a median for a cell that is not supported (unsupported BQN cells: med_base and med_alt NA)",
      { cb <- rd(path(O, "s9b_cells.csv")); any(cb$status_base != "supported") &&
          all(is.na(cb$med_base[cb$status_base != "supported"])) && all(is.na(cb$med_alt[cb$status_alt != "supported"])) })
check("S9-14", "DB1C validity rules (descriptive): documented V_Yield == 1 leaves no eligible observations in any expected DB1C cell; provisional and floor-only listed",
      all(val$fare_status[val$validity_rule == "documented_v1"] == "no eligible fare observations") && all(c("provisional_v0", "floor_only") %in% val$validity_rule))
check("S9-15", "Disclosure manifests list every result file; RESTRICTED files include the fare-level and difference tables",
      { m <- rd(path(O, "s9b_disclosure_manifest.csv")); all(c("s9b_cells.csv", "s9b_changes.csv", "s9b_criteria.csv") %in% m$file) &&
          all(startsWith(m$classification[m$file %in% c("s9b_cells.csv", "s9b_changes.csv")], "RESTRICTED")) })
rc0 <- C()
check("S9-24", "Stage C without a valid D4 approval: blocking FAIL, fail-closed",
      rc0$blocking_fail && rc0$checks$status[rc0$checks$id == "S9-G02"] == "FAIL" && !file_exists(path(O, "s9c_coverage_cells.csv")))
wrong4 <- if (dec4$rule_outcome == "a1") "nominal25" else "a1"
ap4b <- approve_stage("d4", wrong4, "decisions/d4.md", O, APR); ap4 <- approve_stage("d4", dec4$rule_outcome, "decisions/d4.md", O, APR)
rc <- C(); cc <- rd(path(O, "s9c_coverage_cells.csv"))
s7 <- run_s6_s7(out = "outputs/s7_check", read_fun = rcache, reg_file = REG, quiet = TRUE,
                floor = if (dec4$rule_outcome == "a1") { fq <- q_label(seq(q_index(2010, 1), q_index(2026, 2)))
                  c(setNames(a1_floor(cpi_lookup(cpi_methods(read_bls_cpi("data/raw/cpi/CUUR0000SA0_2026-12-11.txt")), right7), fq), fq), "2026Q3" = 25) } else 25)
c7 <- rd("outputs/s7_check/s7_coverage_cells.csv")
check("S9-13", "Stage C (after a refused wrong D4 approval and a correct one): PASS; statuses identical to the S7 functions run with the same floor; C8 annual fallback columns kept",
      !ap4b$ok && ap4$ok && !rc$blocking_fail &&
        identical(arrange(cc, airport, era, period_q)$fare_status, arrange(c7, airport, era, period_q)$fare_status) &&
        all(c("annual_period_complete", "sample_threshold_met", "fallback_eligible") %in% names(rd(path(O, "s9c_annual_fallback.csv")))))
# Upstream rerun invalidates downstream working outputs; approvals and archived evidence untouched.
apr_before <- readLines(APR); ra2 <- A()
check("S9-25", "Re-running stage A deletes stage B and C working outputs; approvals file and archived evidence untouched; D4 approval void until B is re-run",
      !file_exists(path(O, "s9b_cells.csv")) && !file_exists(path(O, "s9c_coverage_cells.csv")) && identical(readLines(APR), apr_before) &&
        file_exists("decisions/evidence/archive_s9/keep.txt") && is.null(valid_approval("d4", O, APR)) && !is.null(valid_approval("d7", O, APR)))
writeLines("# D7 decision (edited after approval)", "decisions/d7.md")
check("E04", "Editing the decision record after approval voids the approval (stage B blocked)",
      is.null(valid_approval("d7", O, APR)) && B()$blocking_fail)
writeLines("# D7 decision (test)", "decisions/d7.md")
# CPI incomplete for a fare quarter -> blocking (S9-20)
file_copy("data/raw/cpi/CUUR0000SA0_2026-12-11.txt", path(tmp, "cpi_keep.txt"))
mk_cpi_file("data/raw/cpi/CUUR0000SA0_2026-12-11.txt", last = "2026-05")
invisible(register_manual("data/raw/cpi/CUUR0000SA0_2026-12-11.txt", "CPI", "2010-01+", supersede = TRUE, reg = REG))
r20 <- do.call(run_s9a, modifyList(ARGS, list(out = "outputs/cpi_short")))
check("S9-20", "CPI quarter incomplete (2026Q2 has two months) -> S9-I08 blocking FAIL; fail-closed; evidence names 2026Q2",
      r20$blocking_fail && r20$checks$status[r20$checks$id == "S9-I08"] == "FAIL" && !file_exists("outputs/cpi_short/s9a_levels.csv") &&
        any(rd("outputs/cpi_short/s9a_failed_run/failure_evidence.csv")$period == "2026Q2"))
# Changed cache -> fail-closed (S9-16)
p <- bprov$local_file[5]; file_copy(p, path(tmp, "k.rds")); wcache(readRDS(p)[-1, ], p)
r16 <- do.call(run_s9a, modifyList(ARGS, list(out = "outputs/defect")))
check("S9-16", "Changed DB1B cache -> S9-I03 blocking FAIL; fail-closed; failure evidence in its own folder",
      r16$blocking_fail && r16$checks$status[r16$checks$id == "S9-I03"] == "FAIL" && !file_exists("outputs/defect/s9a_levels.csv") &&
        file_exists("outputs/defect/s9a_failed_run/failure_evidence.csv"))
setwd(old)

out <- bind_rows(results)
print(as.data.frame(out[, c("id", "result", "scenario")]), right = FALSE)
dir_create("tests/phase0b"); write_csv(out, "tests/phase0b/last_s9_results.csv")
cat(sprintf("\n%d/%d PASS\n", sum(out$result == "PASS"), nrow(out)))
if (any(out$result != "PASS")) quit(status = 1)
