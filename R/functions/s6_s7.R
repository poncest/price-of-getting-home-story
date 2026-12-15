# =============================================================================
# PGH · Phase 0B S6 (DB1C reporting-quarter assignment, D3) and
#       S7 (airport discovery and PROVISIONAL fare-cell coverage)
# -----------------------------------------------------------------------------
# Implements, without adding criteria:
#   _PLAN.md §2 (scope), §7 (thresholds, coverage denominator, four fare-cell
#   statuses, era-specific fare screens), and
#   decisions/2026-12-11_phase0b_preregistration.md D3 and C6.
#
# S6 applies the APPROVED D3 rule: each DB1C market row takes its reporting
#   quarter (RpYear/RpQuarter). A DB1C quarter is a fare cell only if all three
#   reporting months fall inside [DB1C_FIRST_MONTH, DB1C_EXPECTED_LATEST];
#   otherwise it is an "incomplete quarter" (not a fare cell, not missing).
#   A reporting month inside the boundary that is absent or fails custody is
#   "missing source data" (blocking).
# S7 discovers PR airports from the complete T-100 history (no airport list),
#   builds the expected airport-quarter grid (T-100 class F, seats > 0,
#   mainland -> PR airport), and gives every cell exactly one of the four
#   statuses. Sample adequacy uses SAMPLED inbound passengers (never expanded).
#
# PROVISIONAL: the $25 nominal floor is a parameter, because D4 may replace it
#   (C6: coverage, annual fallback and gate are recomputed under the D4 primary
#   floor). DB1C coverage is conditional on the provisional V_Yield screen.
# No fare statistic (mean, median, real fare) is computed or written here.
# No airport code appears in this file: airports come from T-100 only.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })

S6S7_VERSION <- "0B-S6S7-2"   # -2: C8 annual fallback split, C9 custody disclosure, MktID text check, stale-output invalidation

# Approved thresholds (_PLAN.md §7, unchanged since 2026-12-10)
MIN_PAX_QUARTER  <- 100    # sampled inbound passengers per airport-quarter
MIN_PAX_YEAR     <- 400    # annual fallback, sampled inbound passengers per airport-year
COVERAGE_TARGET  <- 0.95   # share of expected airport-quarters "supported"
FARE_FLOOR_PROVISIONAL <- 25   # USD nominal; provisional until D4 (C6)
PARTIAL_MONTH    <- 0.5    # D1-a partial-month rule (same as S5)

FARE_STATUSES <- c("supported", "insufficient sample", "no eligible fare observations", "missing source data")
INCOMPLETE_Q  <- "incomplete quarter"
DB1C_VALIDITY_LABEL <- "V_Yield == \"0\" (PROVISIONAL; V_Yield UNRESOLVED)"
DB1B_VALIDITY_LABEL <- "BulkFare == 0"

if (!exists("MAINLAND")) MAINLAND <- c(state.abb, "DC")
if (!exists("chk")) chk <- function(id, decision, check, blocking, ok, detail = "") {
  tibble(id, decision, check, blocking,
         status = if (is.na(ok)) "INFO" else if (ok) "PASS" else "FAIL", detail = as.character(detail))
}

# ---- Period helpers -----------------------------------------------------------
q_index  <- function(y, q) as.integer(y) * 4L + as.integer(q) - 1L
q_label  <- function(i) sprintf("%dQ%d", i %/% 4L, i %% 4L + 1L)
q_parse  <- function(s) q_index(substr(s, 1, 4), substr(s, 6, 6))           # "2010Q1"
ym_parse <- function(s) as.integer(substr(s, 1, 4)) * 12L + as.integer(substr(s, 6, 7)) - 1L   # "2025-07"
ym_of_q  <- function(qi) (qi %/% 4L) * 12L + (qi %% 4L) * 3L + 0:2          # three months of a quarter
q_of_ym  <- function(ym) (ym %/% 12L) * 4L + (ym %% 12L) %/% 3L
ym_lab   <- function(i) sprintf("%d-%02d", i %/% 12L, i %% 12L + 1L)

# =============================================================================
# S6 · DB1C reporting-quarter assignment (D3)
# =============================================================================

# Quarters touched by the DB1C window, classified from the frozen boundary only
# (never from the data). Changing DB1C_EXPECTED_LATEST is the only way a quarter
# becomes complete.
db1c_quarter_frame <- function(first_month, latest_month) {
  f <- ym_parse(first_month); l <- ym_parse(latest_month)
  qs <- seq(q_of_ym(f), q_of_ym(l))
  tibble(q = qs, period_q = q_label(qs)) |>
    rowwise() |>
    mutate(months = paste(ym_lab(ym_of_q(q)), collapse = ","),
           months_in_boundary = sum(ym_of_q(q) >= f & ym_of_q(q) <= l),
           boundary_class = if (months_in_boundary == 3L) "fare quarter" else INCOMPLETE_Q) |>
    ungroup()
}

# Per reporting month: is a validated, unchanged cache available?
# Custody: cache checksum = provenance row; raw checksum recorded at caching =
# the ACTIVE register row of that raw zip (the zip itself was hashed in S5).
# C9 (owner, 2026-12-11): by default raw zips are NOT re-hashed here; raw custody
# is inherited from S5 (S5-C01 hashed every active registered file). With
# verify_raw_zips = TRUE the current zip on disk is hashed and compared too.
db1c_month_sources <- function(first_month, latest_month, prov, reg,
                               version = DB1C_PROCESSING_VERSION, verify_raw_zips = FALSE) {
  months <- seq(ym_parse(first_month), ym_parse(latest_month))
  bind_rows(lapply(months, function(m) {
    per <- sprintf("%d%02d", m %/% 12L, m %% 12L + 1L)
    p <- if (nrow(prov)) prov[prov$source == "DB1C" & prov$period == per, , drop = FALSE] else prov
    issue <- if (nrow(p) != 1) "no cache provenance row"
      else if (p$processing_version != version) "processing version"
      else if (!file_exists(p$cache_file)) "cache missing"
      else if (prov_md5(p$cache_file) != p$cache_md5) "cache checksum changed"
      else if (!nrow(active_row(reg, p$raw_file)) || active_row(reg, p$raw_file)$md5 != p$raw_md5) "raw zip not the active registered file"
      else if (verify_raw_zips && (!file_exists(p$raw_file) || prov_md5(p$raw_file) != p$raw_md5)) "raw zip missing or changed on disk"
      else if (p$reporting_months != per) "file holds other reporting months"
      else if (p$mktid_duplicates != "0" || p$mktid_prefix_mismatches != "0") "MktID check failed at caching"
      else NA_character_
    tibble(ym = m, period = per, quarter = q_label(q_of_ym(m)), source_ok = is.na(issue),
           issue = coalesce(issue, ""), cache_file = if (nrow(p) == 1) p$cache_file else NA_character_)
  }))
}

# Quarter status: "incomplete quarter" (boundary), else "missing source data"
# if any of its three months is not available, else "complete".
db1c_quarter_status <- function(qframe, month_src) {
  qframe |> rowwise() |>
    mutate(months_available = sum(month_src$source_ok[month_src$ym %in% ym_of_q(q)]),
           status = if (boundary_class == INCOMPLETE_Q) INCOMPLETE_Q
                    else if (months_available < 3L) "missing source data" else "complete") |>
    ungroup()
}

# Apply D3 to one cached month: period = reporting quarter. Integrity checks
# (blocking): RpQuarter agrees with RpMonth; every row's reporting month equals
# the file's month. Scheduled (as-sold) fields are kept, never used for the cell.
assign_db1c_reporting_quarter <- function(d, file_ym) {
  rp_ym  <- as.integer(d$RpYear) * 12L + as.integer(d$RpMonth) - 1L
  q_ok   <- !is.na(d$RpQuarter) & !is.na(d$RpMonth) & d$RpQuarter == (d$RpMonth - 1L) %/% 3L + 1L
  q_bad  <- sum(!q_ok)
  ym_bad <- sum(!(rp_ym %in% file_ym))
  # D3 Market-ID check repeated on the cache, as CHARACTER strings only (no numeric
  # conversion of MktID, which could lose digits or leading zeros).
  mkt_bad <- if (!is.character(d$MktID)) nrow(d) else
    sum(is.na(d$MktID) | substr(d$MktID, 1, 6) != sprintf("%04d%02d", as.integer(d$RpYear), as.integer(d$RpMonth)), na.rm = TRUE)
  sched_ym <- suppressWarnings(d$SchFlYear * 12L + d$SchFlMonth - 1L)
  d <- d |> mutate(Year = as.integer(RpYear), Quarter = as.integer(RpQuarter),
                   period_q = sprintf("%dQ%d", Year, Quarter),
                   sched_ym = as.integer(sched_ym),
                   sched_q  = if_else(is.na(sched_ym), NA_character_, q_label(q_of_ym(sched_ym))))
  list(data = d, rpquarter_mismatch = q_bad, month_mismatch = ym_bad, mktid_mismatch = mkt_bad,
       mktid_is_character = is.character(d$MktID))
}

# Reported, never pass/fail (D3): share of each reporting quarter's in-scope
# passengers whose scheduled (as-sold) quarter differs, and rows scheduled
# before the first DB1C month (incl. Category Two tickets), which stay in their
# reporting quarter and are counted separately here.
sched_vs_reporting <- function(d_inscope, first_month, screen_label) {
  f <- ym_parse(first_month)
  d_inscope |> group_by(reporting_quarter = period_q) |>
    summarise(screen = screen_label,
              passengers = sum(Passengers),
              pax_sched_quarter_differs = sum(Passengers[!is.na(sched_q) & sched_q != period_q]),
              pax_sched_before_db1c_start = sum(Passengers[!is.na(sched_ym) & sched_ym < f]),
              pax_sched_after_reporting = sum(Passengers[!is.na(sched_ym) & sched_q > period_q]),
              pax_sched_missing = sum(Passengers[is.na(sched_ym)]), .groups = "drop") |>
    mutate(share_sched_quarter_differs = pax_sched_quarter_differs / passengers,
           share_sched_before_db1c_start = pax_sched_before_db1c_start / passengers)
}

# =============================================================================
# S7 · Airport discovery, expected grid, fare cells, coverage, annual fallback
# =============================================================================

# T-100 month status within the frozen boundary (same rule as S5 D1-a).
t100_month_status <- function(month_rows, first_ym, last_ym, partial = PARTIAL_MONTH) {
  mr <- month_rows |> group_by(ym) |> summarise(rows = sum(rows), n_files = n_distinct(file), .groups = "drop")
  tibble(ym = seq(first_ym, last_ym)) |> left_join(mr, by = "ym") |>
    mutate(year = ym %/% 12L) |> group_by(year) |> mutate(year_median = median(rows, na.rm = TRUE)) |> ungroup() |>
    mutate(status = case_when(is.na(rows)                    ~ "missing",
                              n_files > 1                    ~ "duplicated across files",
                              rows < partial * year_median   ~ "partial",
                              TRUE                           ~ "complete")) |>
    select(ym, rows, n_files, status)
}

service_label <- function(cls, seats) case_when(
  cls == "F" & seats > 0 ~ "scheduled passenger, class F with seats (included)",
  cls == "F"             ~ "class F, zero seats (excluded)",
  cls == "G"             ~ "scheduled all-cargo, class G (excluded)",
  cls == "L"             ~ "non-scheduled passenger charter, class L (excluded)",
  cls == "P"             ~ "non-scheduled all-cargo charter, class P (excluded)",
  TRUE                   ~ paste0("class ", cls, " (excluded)"))

# Mainland -> PR rows of the T-100 extract, typed. Origin must be in the 50
# states + DC; any PR destination is a candidate (no list).
t100_inbound <- function(inscope) {
  inscope |>
    filter(ORIGIN_STATE_ABR %in% MAINLAND, DEST_STATE_ABR == "PR") |>
    mutate(seats = suppressWarnings(as.numeric(SEATS)), pax = suppressWarnings(as.numeric(PASSENGERS)),
           deps = suppressWarnings(as.numeric(DEPARTURES_PERFORMED)),
           qualifying_row = CLASS == "F" & seats > 0)
}

discover_airports <- function(inb) {
  city <- if ("DEST_CITY_NAME" %in% names(inb)) inb |> count(DEST, DEST_CITY_NAME) |> group_by(DEST) |>
    slice_max(n, n = 1, with_ties = FALSE) |> ungroup() |> select(airport = DEST, city = DEST_CITY_NAME)
    else tibble(airport = character(), city = character())
  by_year <- inb |> mutate(service = service_label(CLASS, seats), year = ym %/% 12L) |>
    group_by(airport = DEST, year, service) |>
    summarise(departures = sum(deps, na.rm = TRUE), seats = sum(seats, na.rm = TRUE),
              passengers = sum(pax, na.rm = TRUE), carriers = n_distinct(UNIQUE_CARRIER),
              months = n_distinct(ym), .groups = "drop")
  q <- inb |> filter(qualifying_row)
  summary <- inb |> distinct(airport = DEST) |>
    left_join(q |> group_by(airport = DEST) |>
                summarise(first_service_month = ym_lab(min(ym)), last_service_month = ym_lab(max(ym)),
                          months_with_service = n_distinct(ym),
                          months_with_passengers = n_distinct(ym[pax > 0]),
                          passengers_total = sum(pax, na.rm = TRUE), .groups = "drop"), by = "airport") |>
    mutate(months_with_service = coalesce(months_with_service, 0L),
           qualifies = months_with_service > 0,
           basis = "T-100 class F, seats > 0, origin in 50 states + DC, 2010-01 to frozen boundary") |>
    left_join(city, by = "airport") |> relocate(city, .after = airport) |> arrange(desc(qualifies), airport)
  list(by_year = by_year |> mutate(qualifies = airport %in% summary$airport[summary$qualifies]) |> arrange(airport, year, service),
       summary = summary, qualifying = sort(summary$airport[summary$qualifies]))
}

# Expected grid: qualifying airport x quarter. A cell is expected only when all
# three T-100 months are complete AND there is class F service with seats > 0.
# If any month is not complete, expected = NA ("undetermined", blocking).
t100_service_grid <- function(inb, qualifying, month_status, quarters) {
  svc <- inb |> filter(qualifying_row, DEST %in% qualifying) |> mutate(q = q_of_ym(ym)) |>
    group_by(airport = DEST, q) |>
    summarise(service_months = n_distinct(ym), t100_departures = sum(deps, na.rm = TRUE),
              t100_seats = sum(seats, na.rm = TRUE), t100_passengers = sum(pax, na.rm = TRUE), .groups = "drop")
  comp <- tibble(q = quarters) |> rowwise() |>
    mutate(t100_complete = all(month_status$status[match(ym_of_q(q), month_status$ym)] %in% "complete")) |> ungroup()
  expand_grid(airport = qualifying, q = quarters) |>
    left_join(comp, by = "q") |> left_join(svc, by = c("airport", "q")) |>
    mutate(across(c(service_months, t100_departures, t100_seats, t100_passengers), \(x) coalesce(x, 0)),
           expected = if_else(t100_complete, service_months > 0, NA),
           service_zero_passengers = expected %in% TRUE & t100_passengers == 0)
}

# Era quarter list: DB1B from config; DB1C from the S6 quarter frame.
era_quarters <- function(db1b_first, db1b_last, db1c_qstatus) {
  bind_rows(tibble(era = "DB1B", q = seq(q_parse(db1b_first), q_parse(db1b_last)), db1c_quarter_class = NA_character_),
            tibble(era = "DB1C", q = db1c_qstatus$q, db1c_quarter_class = db1c_qstatus$status)) |>
    mutate(period_q = q_label(q))
}

# ---- Survey records: standardise, then the §7 screens in order ------------------
std_db1b <- function(d) d |>
  transmute(era = "DB1B", period_q = sprintf("%dQ%d", as.integer(Year), as.integer(Quarter)),
            Origin, Dest, OriginState, DestState, Passengers = as.numeric(Passengers),
            fare = as.numeric(MktFare), valid_flag = as.numeric(BulkFare) %in% 0)
std_db1c <- function(d) d |>
  transmute(era = "DB1C", period_q, Origin, Dest, OriginState, DestState, Passengers = as.numeric(Passengers),
            fare = as.numeric(MktAmount), valid_flag = V_Yield %in% "0")

floor_for <- function(floor, period_q) {
  f <- if (length(floor) == 1L && is.null(names(floor))) rep(floor, length(period_q)) else unname(floor[period_q])
  if (anyNA(f)) stop("Fare floor undefined for: ", paste(unique(period_q[is.na(f)]), collapse = ", "), call. = FALSE)
  f
}

# Returns the screened records (no fare values kept beyond the floor test) and
# a tally of records and passengers after each step, by era and quarter.
screen_survey <- function(od, qualifying, floor = FARE_FLOOR_PROVISIONAL) {
  tally <- function(d, step) d |> group_by(era, period_q) |>
    summarise(step = step, records = n(), passengers = sum(pmax(Passengers, 0), na.rm = TRUE), .groups = "drop")
  s0 <- od
  s1 <- filter(s0, OriginState %in% MAINLAND, DestState == "PR", Dest %in% qualifying)   # inbound only (primary)
  s2 <- filter(s1, !is.na(Passengers), Passengers > 0)
  s3 <- filter(s2, valid_flag)
  s4 <- s3[!is.na(s3$fare) & s3$fare >= floor_for(floor, s3$period_q), , drop = FALSE]
  list(kept = s4 |> transmute(era, period_q, airport = Dest, Passengers),
       inscope = s2 |> transmute(era, period_q, airport = Dest, Passengers),
       tally = bind_rows(tally(s0, "0 all cached records touching PR"),
                         tally(s1, "1 inbound: mainland origin -> qualifying PR airport"),
                         tally(s2, "2 valid passenger weight (non-missing, > 0)"),
                         tally(s3, "3 era validity (DB1B BulkFare == 0; DB1C V_Yield == \"0\", provisional)"),
                         tally(s4, "4 fare floor (provisional)")))
}

# One row per qualifying airport x era quarter. fare_status is one of the four
# statuses for every fare quarter; "incomplete quarter" is separate and outside
# the denominator. in_denominator = expected & fare quarter.
fare_cells <- function(grid, eq, screened, source_status, floor_label, min_pax = MIN_PAX_QUARTER) {
  agg  <- screened$kept |> group_by(era, period_q, airport) |>
    summarise(records = n(), sampled_pax = sum(Passengers), .groups = "drop")
  agg0 <- screened$inscope |> group_by(era, period_q, airport) |>
    summarise(records_inscope = n(), sampled_pax_inscope = sum(Passengers), .groups = "drop")
  eq |> inner_join(grid, by = "q", relationship = "many-to-many") |>
    left_join(source_status, by = c("era", "period_q")) |>
    left_join(agg0, by = c("era", "period_q", "airport")) |>
    left_join(agg,  by = c("era", "period_q", "airport")) |>
    mutate(across(c(records, sampled_pax, records_inscope, sampled_pax_inscope), \(x) coalesce(x, 0)),
           source_ok = coalesce(source_ok, FALSE),
           fare_quarter = era == "DB1B" | db1c_quarter_class %in% c("complete", "missing source data"),
           fare_status = case_when(!fare_quarter           ~ INCOMPLETE_Q,
                                   !source_ok              ~ "missing source data",
                                   records == 0            ~ "no eligible fare observations",
                                   sampled_pax < min_pax   ~ "insufficient sample",
                                   TRUE                    ~ "supported"),
           in_denominator = if_else(fare_quarter, expected, FALSE),
           year = q %/% 4L,
           validity_rule = if_else(era == "DB1C", DB1C_VALIDITY_LABEL, DB1B_VALIDITY_LABEL),
           fare_floor = floor_label,
           conditional_on = if_else(era == "DB1C", "provisional V_Yield screen; D4 floor (C6)", "D4 floor (C6)")) |>
    select(airport, era, period_q, year, expected, in_denominator, fare_status, records, sampled_pax,
           records_inscope, sampled_pax_inscope, source_ok, source_issue, t100_complete, service_months,
           t100_departures, t100_seats, t100_passengers, service_zero_passengers,
           validity_rule, fare_floor, conditional_on) |>
    arrange(airport, era, period_q)
}

coverage_summary <- function(cells, target = COVERAGE_TARGET) {
  d <- filter(cells, in_denominator %in% TRUE)
  one <- function(x, scope, airport = "all") tibble(
    scope, airport, expected_cells = nrow(x), supported = sum(x$fare_status == "supported"),
    insufficient_sample = sum(x$fare_status == "insufficient sample"),
    no_eligible_fare_obs = sum(x$fare_status == "no eligible fare observations"),
    missing_source_data = sum(x$fare_status == "missing source data"),
    coverage = if (nrow(x)) sum(x$fare_status == "supported") / nrow(x) else NA_real_)
  overall <- bind_rows(one(d, "all eras"), one(filter(d, era == "DB1B"), "DB1B 2010Q1-2025Q2"),
                       one(filter(d, era == "DB1C"), "DB1C 2025Q3+ (PROVISIONAL V_Yield screen)"))
  by_ap <- bind_rows(lapply(split(d, list(d$airport, d$era), drop = TRUE), function(x)
    one(x, paste(x$era[1], "by airport"), x$airport[1])))
  bind_rows(overall, by_ap) |>
    mutate(meets_95 = coverage >= target, status = "PROVISIONAL (recomputed under D4 primary floor, C6)")
}

# Annual fallback, per airport x era x calendar year, over EXPECTED fare cells
# only. Uses sampled passengers. Clarification C8 (owner, 2026-12-11, before any
# S7 real-data result): sample adequacy and temporal completeness are separate.
#   sample_threshold_met   = sampled_pax_year >= 400 (computed for every era-year)
#   annual_period_complete = all four quarters of the calendar year are fare
#                            quarters of THIS era (DB1B 2025, DB1C 2025 and
#                            DB1C 2026 are not)
#   fallback_eligible      = both TRUE and no quarter with missing source data.
# A partial era-year is never "supported", whatever its passenger count.
annual_fallback <- function(cells, eq, min_pax_year = MIN_PAX_YEAR) {
  era_q_per_year <- eq |> filter(era == "DB1B" | db1c_quarter_class != INCOMPLETE_Q) |>
    mutate(year = q %/% 4L) |> count(era, year, name = "era_quarters_in_year")
  cells |> filter(in_denominator %in% TRUE) |>
    group_by(airport, era, year) |>
    summarise(expected_quarters = n(), quarters_supported = sum(fare_status == "supported"),
              quarters_missing_source = sum(fare_status == "missing source data"),
              records_year = sum(records), sampled_pax_year = sum(sampled_pax), .groups = "drop") |>
    left_join(era_q_per_year, by = c("era", "year")) |>
    mutate(annual_period_complete = era_quarters_in_year == 4L,
           sample_threshold_met = sampled_pax_year >= min_pax_year,
           fallback_eligible = annual_period_complete & sample_threshold_met & quarters_missing_source == 0,
           fallback_needed = quarters_supported < expected_quarters,
           annual_status = case_when(quarters_missing_source > 0       ~ "missing source data",
                                     !annual_period_complete           ~ "partial era-year (not eligible)",
                                     records_year == 0                 ~ "no eligible fare observations",
                                     !sample_threshold_met             ~ "insufficient sample",
                                     TRUE                              ~ "supported")) |>
    arrange(airport, era, year)
}

# Static guard: no airport code literal in the S6/S7 code path.
airport_literals_in <- function(files, codes) {
  txt <- unlist(lapply(files, readLines, warn = FALSE))
  txt <- txt[!grepl("^\\s*#", txt)]
  codes[vapply(codes, function(cd) any(grepl(paste0("[\"']", cd, "[\"']"), txt)), logical(1))]
}

# =============================================================================
# Orchestration (called by R/05_phase0b_s6_s7.R; tests call it on a fake project)
# =============================================================================
run_s6_s7 <- function(out = "outputs/phase0b", read_fun = read_cache, floor = FARE_FLOOR_PROVISIONAL,
                      floor_label = "$25 nominal (provisional, pending D4)",
                      t100_dir = "data/raw/t100", reg_file = REGISTER_FILE,
                      db1b_prov_file = DB1B_PROV_FILE, db1c_prov_file = DB1C_PROV_FILE, quiet = FALSE,
                      verify_raw_zips = FALSE) {
  t0 <- Sys.time(); dir_create(out)
  say <- function(...) if (!quiet) message(...)
  # Invalidate earlier S6/S7 outputs first: a run that stops early never leaves an
  # earlier run's S7 results beside its own report (same rule as 0A, F07).
  stale <- dir_ls(out, regexp = "/(s6_|s7_|s6_s7_)[^/]*$", recurse = FALSE)
  if (length(stale)) file_delete(stale)
  checks <- list(); add <- function(x) checks[[length(checks) + 1]] <<- x
  reg <- read_register(reg_file)

  # ---------------- S6 ----------------
  qframe   <- db1c_quarter_frame(DB1C_FIRST_MONTH, DB1C_EXPECTED_LATEST)
  msrc     <- db1c_month_sources(DB1C_FIRST_MONTH, DB1C_EXPECTED_LATEST, read_prov(db1c_prov_file), reg,
                                 verify_raw_zips = verify_raw_zips)
  add(chk("S6-00", "Custody (C9)", "How raw DB1C zip custody is established in this run", FALSE, NA,
          if (verify_raw_zips) "raw zips re-hashed in this run and compared with the checksum recorded at caching"
          else "raw zips NOT re-hashed in this run; raw custody inherited from S5 (S5-C01). This run verifies each cache checksum, its provenance row, and that the recorded raw checksum is the active register row"))
  qstatus  <- db1c_quarter_status(qframe, msrc)
  bad_m <- filter(msrc, !source_ok)
  add(chk("S6-01", "D3", "Every DB1C reporting month inside the frozen boundary has a validated, unchanged cache", TRUE,
          !nrow(bad_m), if (nrow(bad_m)) paste(glue("{bad_m$period}: {bad_m$issue}"), collapse = "; ") else glue("{nrow(msrc)}/{nrow(msrc)} months")))

  say("S6: assigning DB1C reporting quarters ...")
  db1c <- list(); q_bad <- 0; m_bad <- 0; k_bad <- 0; k_chr <- TRUE
  for (i in which(msrc$source_ok)) {
    d <- read_fun(msrc$cache_file[i])
    a <- assign_db1c_reporting_quarter(d, msrc$ym[i])
    q_bad <- q_bad + a$rpquarter_mismatch; m_bad <- m_bad + a$month_mismatch
    k_bad <- k_bad + a$mktid_mismatch; k_chr <- k_chr && a$mktid_is_character
    db1c[[length(db1c) + 1]] <- a$data |> select(any_of(c("period_q", "sched_ym", "sched_q", "Origin", "Dest", "OriginState",
                                                          "DestState", "Passengers", "MktAmount", "V_Yield")))
  }
  db1c <- bind_rows(db1c)
  add(chk("S6-02", "D3", "RpQuarter agrees with RpMonth on every cached row", TRUE, q_bad == 0, glue("{q_bad} rows disagree")))
  add(chk("S6-03", "D3", "Every row's RpYear/RpMonth equals its file's reporting month", TRUE, m_bad == 0, glue("{m_bad} rows disagree")))
  add(chk("S6-03b", "D3", "MktID stored as text and its first six characters equal RpYear/RpMonth on every cached row (string comparison, no numeric conversion)",
          TRUE, k_chr && k_bad == 0, glue("MktID character: {k_chr}; {k_bad} rows disagree")))
  rows_q <- if (nrow(db1c)) count(db1c, period_q, name = "pr_rows") else tibble(period_q = character(), pr_rows = integer())
  qstatus <- qstatus |> left_join(rows_q, by = "period_q") |> mutate(pr_rows = coalesce(pr_rows, 0L))
  fq <- qstatus$period_q[qstatus$status != INCOMPLETE_Q]; iq <- qstatus$period_q[qstatus$status == INCOMPLETE_Q]
  add(chk("S6-04", "D3", "DB1C quarters classified from the frozen boundary (reporting quarter)", FALSE, NA,
          glue("fare quarters: {paste(fq, collapse = ', ')}; incomplete (not fare cells, not missing): {if (length(iq)) paste(iq, collapse = ', ') else 'none'}")))
  write_csv(msrc |> select(-ym), path(out, "s6_db1c_months.csv"))
  write_csv(qstatus |> select(-q), path(out, "s6_db1c_quarters.csv"))

  s6_fail <- any(vapply(checks, function(x) x$blocking && x$status == "FAIL", logical(1)))
  if (s6_fail) {
    say("S6 blocking failure: S7 not run (no S7 output may use DB1C before D3 is applied).")
    return(finish_s6_s7(checks, out, t0, s7_ran = FALSE))
  }

  # ---------------- S7: T-100 ----------------
  say("S7: scanning T-100 history ...")
  t100_files <- dir_ls(t100_dir, regexp = "/T100_[0-9]{4}\\.csv$", recurse = FALSE)
  cust <- vapply(t100_files, function(f) verify_registered(f, reg_file)$ok, logical(1))
  add(chk("S7-01", "Provenance", "Every T-100 file used is registered and unchanged", TRUE,
          length(t100_files) > 0 && all(cust), if (all(cust)) glue("{length(t100_files)} files") else paste(path_file(t100_files[!cust]), collapse = ", ")))
  scans <- lapply(t100_files[cust], scan_t100_file)
  month_rows <- bind_rows(lapply(scans, `[[`, "month_rows"))
  inscope    <- bind_rows(lapply(scans, `[[`, "inscope")); rm(scans)
  mstat <- t100_month_status(month_rows, ym_parse(T100_FIRST_MONTH), ym_parse(T100_EXPECTED_LATEST))
  badt <- filter(mstat, status != "complete")
  add(chk("S7-02", "D1-a / §7", "Every T-100 month 2010-01 to the frozen boundary complete (needed to decide expected cells)", TRUE,
          !nrow(badt), if (nrow(badt)) paste(glue("{ym_lab(badt$ym)} {badt$status}"), collapse = "; ") else glue("{nrow(mstat)}/{nrow(mstat)} months")))

  inb  <- t100_inbound(inscope)
  disc <- discover_airports(inb)
  nonq <- setdiff(disc$summary$airport, disc$qualifying)
  add(chk("S7-03", "§2 discovery", "At least one PR airport qualifies from the complete T-100 history (no airport list)", TRUE,
          length(disc$qualifying) > 0,
          glue("qualifying: {paste(disc$qualifying, collapse = ', ')}; PR destinations from the mainland that do not qualify: ",
               "{if (length(nonq)) paste(nonq, collapse = ', ') else 'none'}")))
  write_csv(disc$by_year, path(out, "s7_airport_discovery.csv"))
  write_csv(disc$summary, path(out, "s7_airport_summary.csv"))

  # ---------------- S7: survey sources and screens ----------------
  eq <- era_quarters(DB1B_FIRST_QUARTER, DB1B_LAST_QUARTER, qstatus)
  grid <- t100_service_grid(inb, disc$qualifying, mstat, sort(unique(eq$q)))
  say("S7: reading DB1B caches ...")
  db1b_prov <- read_prov(db1b_prov_file)
  db1b_src <- bind_rows(lapply(eq$period_q[eq$era == "DB1B"], function(per) {
    p <- if (nrow(db1b_prov)) db1b_prov[db1b_prov$source == "DB1B" & db1b_prov$period == per, , drop = FALSE] else db1b_prov
    issue <- if (nrow(p) != 1) "no provenance row" else if (p$processing_version != DB1B_PROCESSING_VERSION) "processing version"
      else if (!file_exists(p$local_file)) "cache missing" else if (prov_md5(p$local_file) != p$cache_md5) "cache checksum changed" else NA_character_
    tibble(era = "DB1B", period_q = per, source_ok = is.na(issue), source_issue = coalesce(issue, ""),
           file = if (nrow(p) == 1) p$local_file else NA_character_)
  }))
  db1b <- bind_rows(lapply(db1b_src$file[db1b_src$source_ok], function(f)
    std_db1b(read_fun(f) |> select(Year, Quarter, Origin, Dest, OriginState, DestState, Passengers, MktFare, BulkFare))))
  db1c_src <- qstatus |> transmute(era = "DB1C", period_q, source_ok = status == "complete",
                                   source_issue = if_else(status == "missing source data", "reporting month missing or failed custody", ""))
  src <- bind_rows(select(db1b_src, -file), db1c_src)
  od <- bind_rows(db1b, if (nrow(db1c)) std_db1c(db1c))
  scr <- screen_survey(od, disc$qualifying, floor)
  write_csv(scr$tally |> arrange(era, period_q, step), path(out, "s7_fare_screen_tally.csv"))

  # D3 reported share (not pass/fail), two views, both before any fare conclusion.
  if (nrow(db1c)) {
    d_in <- db1c |> filter(OriginState %in% MAINLAND, DestState == "PR", Dest %in% disc$qualifying, !is.na(Passengers), Passengers > 0)
    svr <- bind_rows(sched_vs_reporting(d_in, DB1C_FIRST_MONTH, "geographic + weight screens"),
                     sched_vs_reporting(d_in |> filter(V_Yield %in% "0", MktAmount >= floor_for(floor, period_q)),
                                        DB1C_FIRST_MONTH, glue("+ provisional V_Yield + {floor_label}")))
    write_csv(svr, path(out, "s6_db1c_sched_vs_reporting.csv"))
    add(chk("S6-05", "D3", "Share of in-scope passengers whose scheduled quarter differs from the reporting quarter (reported, not pass/fail)", FALSE, NA,
            paste(glue("{svr$reporting_quarter[svr$screen == 'geographic + weight screens']}: ",
                       "{sprintf('%.2f%%', 100 * svr$share_sched_quarter_differs[svr$screen == 'geographic + weight screens'])}"), collapse = "; ")))
  }

  # ---------------- S7: cells, coverage, fallback ----------------
  cells <- fare_cells(grid, eq, scr, src, floor_label)
  und <- filter(cells, is.na(expected))
  add(chk("S7-04", "§7 denominator", "Every airport-quarter's expected status is determined (T-100 complete)", TRUE, !nrow(und),
          if (nrow(und)) glue("{nrow(und)} undetermined cells") else glue("{nrow(cells)} cells")))
  dup <- cells |> count(airport, era, period_q) |> filter(n > 1)
  full <- nrow(cells) == length(disc$qualifying) * nrow(eq) && !nrow(dup)
  add(chk("S7-05", "§7 coverage table", "Complete table: every qualifying airport x every era quarter exactly once", TRUE, full,
          glue("{nrow(cells)} rows = {length(disc$qualifying)} airports x {nrow(eq)} quarters")))
  miss <- filter(cells, in_denominator %in% TRUE, fare_status == "missing source data")
  add(chk("S7-06", "§7 source completeness", "No expected airport-quarter has missing source data", TRUE, !nrow(miss),
          if (nrow(miss)) paste(unique(glue("{miss$era} {miss$period_q}")), collapse = ", ") else "0 cells"))
  zp <- filter(cells, service_zero_passengers)
  add(chk("S7-07", "C5 (context)", "Expected cells with class F seats but zero T-100 passengers (kept in denominator; listed)", FALSE, NA,
          if (nrow(zp)) paste(glue("{zp$airport} {zp$period_q}"), collapse = ", ") else "none"))
  cov <- coverage_summary(cells)
  for (s in c("all eras", "DB1B 2010Q1-2025Q2", "DB1C 2025Q3+ (PROVISIONAL V_Yield screen)")) {
    r <- cov[cov$scope == s, ]
    add(chk(paste0("S7-C", match(s, c("all eras", "DB1B 2010Q1-2025Q2", "DB1C 2025Q3+ (PROVISIONAL V_Yield screen)"))),
            "§7 coverage (PROVISIONAL)", glue("Coverage >= 95% of expected airport-quarters: {s}"), FALSE, r$meets_95,
            glue("{r$supported}/{r$expected_cells} supported ({sprintf('%.1f%%', 100 * r$coverage)}); insufficient {r$insufficient_sample}; ",
                 "no eligible {r$no_eligible_fare_obs}; missing {r$missing_source_data}")))
  }
  fb <- annual_fallback(cells, eq)
  need <- filter(fb, fallback_needed)
  add(chk("S7-08", "§7 annual fallback (PROVISIONAL; C8)", "Annual fallback for airport-years with an unsupported expected quarter: eligible only if >= 400 sampled inbound pax AND a complete era-year", FALSE, NA,
          if (nrow(need)) paste(glue("{need$airport} {need$era} {need$year}: {need$annual_status} ",
                                     "({need$sampled_pax_year} sampled; threshold met {need$sample_threshold_met}; period complete {need$annual_period_complete})"), collapse = "; ")
          else "no airport-year needs the fallback"))
  write_csv(cells, path(out, "s7_coverage_cells.csv"))
  write_csv(cov, path(out, "s7_coverage_summary.csv"))
  write_csv(fb, path(out, "s7_annual_fallback.csv"))
  finish_s6_s7(checks, out, t0, s7_ran = TRUE, floor_label = floor_label)
}

finish_s6_s7 <- function(checks, out, t0, s7_ran, floor_label = "") {
  res <- bind_rows(checks)
  write_csv(res, path(out, "s6_s7_checks.csv"))
  bf <- filter(res, blocking, status == "FAIL")
  verdict <- if (nrow(bf)) "FAIL — blocking checks not passed" else "PASS — all blocking checks passed (coverage PROVISIONAL)"
  md <- c("# PGH · Phase 0B S6 (D3 period assignment) and S7 (discovery, provisional coverage)", "",
          glue("Generated {format(Sys.time(), '%Y-%m-%d %H:%M %Z')} by R/05_phase0b_s6_s7.R ({S6S7_VERSION}; {round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min)."),
          "Criteria: `_PLAN.md` §2, §7; `decisions/2026-12-11_phase0b_preregistration.md` D3, C5, C6; `decisions/2026-12-11_s6_s7_implementation_clarifications.md` C8, C9.", "",
          "**PROVISIONAL.** Coverage and annual fallback are recomputed after D4 selects the primary fare floor (C6). ",
          glue("Fare floor used here: {floor_label}. DB1C cells are conditional on the provisional `V_Yield == \"0\"` screen; `V_Yield` is UNRESOLVED. "),
          "No fare statistic is computed. No DB1C fare conclusion, cross-era series or substantive finding.", "",
          if (!s7_ran) "**S7 not run:** an S6 blocking check failed." else NULL, "",
          glue("## Verdict: {verdict}"), "",
          "| ID | Decision | Check | Blocking | Status | Detail |", "|---|---|---|---|---|---|",
          glue("| {res$id} | {res$decision} | {res$check} | {ifelse(res$blocking, 'yes', 'no')} | {res$status} | {gsub('\\\\|', '/', res$detail)} |"))
  writeLines(md, path(out, "s6_s7_report.md"))
  list(checks = res, blocking_fail = nrow(bf) > 0, verdict = verdict)
}
