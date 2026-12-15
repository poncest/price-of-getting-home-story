# =============================================================================
# PGH · Phase 0B S8 — cross-source reconciliation diagnostic (D6)
# -----------------------------------------------------------------------------
# Implements decisions/2026-12-11_phase0b_preregistration.md D6 and C5, with
# decisions/2026-12-11_s8_implementation_decisions.md C10–C14. No new criterion.
#
#   R(a,q) = k_era x sampled survey passengers (mainland -> a, geographic and
#            weight screens only) / T-100 class-F passengers (mainland -> a)
#   k = 10 (DB1B), 2.5 (DB1C): nominal design factors. R = 1 is NOT a target;
#   the diagnostic is about stability of R, within and across eras.
#
# DIAGNOSTIC AND NON-BLOCKING: no flag changes the exit status. Only custody,
# completeness and implementation-integrity failures block.
# Reads passengers and carrier codes only: no fare column is read or written.
# Requires R/functions/s6_s7.R (period helpers, D3 assignment, T-100 scan, discovery).
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })

S8_VERSION <- "0B-S8-2"   # -2: fail-closed on blocking failures (C15); C10 population wording (C17)

# ---- D6 parameters (preregistered; unchanged) ------------------------------------
D6_EXPANSION   <- c(DB1B = 10, DB1C = 2.5)
D6_REF_FIRST   <- "2013Q1"
D6_REF_LAST    <- "2025Q2"
D6_SHOCK_Q     <- c(seq(q_index(2017, 3), q_index(2018, 2)),    # Hurricane María 2017Q3–2018Q2 (rule 5)
                    seq(q_index(2020, 2), q_index(2021, 2)))    # COVID-19 2020Q2–2021Q2 (rule 5)
D6_MIN_REF     <- 8L
D6_FENCE_K     <- 3
D6_MAD_SCALE   <- 1.4826

# ---- D6 investigation target (C14: preregistered by name; not an airport filter) --
D6_CARRIER_CHECK <- list(airport = "SJU", first_q = "2010Q1", last_q = "2012Q4", trend_last_q = "2013Q4")

CONDITIONS <- c("eligible", "missing source data", "no scheduled service", "zero transported passengers")

# ---- Numerator: expanded survey passengers, geographic + weight screens only ------
# od: era, period_q, Origin, Dest, OriginState, DestState, Passengers (any extra columns ignored)
survey_numerator <- function(od, airports) {
  od |> filter(OriginState %in% MAINLAND, DestState == "PR", Dest %in% airports,
               !is.na(Passengers), Passengers > 0) |>
    group_by(era, period_q, airport = Dest) |>
    summarise(survey_records = n(), survey_sampled = sum(Passengers), .groups = "drop") |>
    mutate(survey_expanded = survey_sampled * unname(D6_EXPANSION[era]))
}

# ---- Denominator: T-100 class F mainland -> airport (C11) --------------------------
# inb = t100_inbound(inscope): mainland -> PR rows with numeric seats/pax.
t100_denominator <- function(inb, airports) {
  f <- inb |> filter(CLASS == "F", DEST %in% airports) |> mutate(q = q_of_ym(ym))
  den <- f |> group_by(airport = DEST, q) |>
    summarise(t100_f_rows = n(), t100_pax = sum(pax, na.rm = TRUE),
              t100_pax_seats_gt0 = sum(pax[seats > 0 & !is.na(seats)], na.rm = TRUE),
              zero_seat_rows_with_pax = sum((is.na(seats) | seats <= 0) & pax > 0, na.rm = TRUE), .groups = "drop")
  zs <- f |> filter((is.na(seats) | seats <= 0), pax > 0) |>
    transmute(airport = DEST, month = ym_lab(ym), period_q = q_label(q), UNIQUE_CARRIER, UNIQUE_CARRIER_ENTITY,
              ORIGIN, SEATS, PASSENGERS, AIRCRAFT_TYPE)
  list(den = den, zero_seat_rows = zs)
}

# ---- Ratio table: one row per airport x D6 quarter ----------------------------------
# quarters: tibble(era, q, period_q) — DB1B quarters and complete DB1C fare quarters only.
# survey_src: tibble(era, period_q, source_ok). month_status: t100_month_status().
ratio_table <- function(airports, quarters, num, den, survey_src, month_status) {
  comp <- tibble(q = unique(quarters$q)) |> rowwise() |>
    mutate(t100_complete = all(month_status$status[match(ym_of_q(q), month_status$ym)] %in% "complete")) |> ungroup()
  expand_grid(airport = airports, quarters) |>
    left_join(comp, by = "q") |>
    left_join(survey_src |> select(era, period_q, survey_source_ok = source_ok), by = c("era", "period_q")) |>
    left_join(num, by = c("era", "period_q", "airport")) |>
    left_join(den, by = c("airport", "q")) |>
    mutate(survey_source_ok = coalesce(survey_source_ok, FALSE),
           across(c(survey_records, survey_sampled, survey_expanded, t100_f_rows, t100_pax, t100_pax_seats_gt0,
                    zero_seat_rows_with_pax), \(x) coalesce(x, 0)),
           condition = case_when(!survey_source_ok | !t100_complete ~ "missing source data",
                                 t100_f_rows == 0                   ~ "no scheduled service",
                                 t100_pax == 0                      ~ "zero transported passengers",
                                 TRUE                               ~ "eligible"),
           R = if_else(condition == "eligible", survey_expanded / t100_pax, NA_real_),
           R_seats_gt0 = if_else(condition == "eligible" & t100_pax_seats_gt0 > 0, survey_expanded / t100_pax_seats_gt0, NA_real_),
           denominators_differ = t100_pax != t100_pax_seats_gt0,
           cross_source_inconsistency = survey_expanded > 0 & condition %in% c("no scheduled service", "zero transported passengers"),
           shock_quarter = q %in% D6_SHOCK_Q,
           in_reference = condition == "eligible" & era == "DB1B" & q >= q_parse(D6_REF_FIRST) & q <= q_parse(D6_REF_LAST) & !shock_quarter) |>
    arrange(airport, q)
}

# ---- Fences (per airport, DB1B reference) -----------------------------------------
reference_fences <- function(rt, k = D6_FENCE_K, min_n = D6_MIN_REF) {
  bind_rows(lapply(split(rt, rt$airport), function(x) {
    r <- x$R[x$in_reference]; n <- length(r)
    if (n < min_n) return(tibble(airport = x$airport[1], n_reference = n, median = NA_real_, mad_s = NA_real_,
                                 lower = NA_real_, upper = NA_real_, fence_type = "insufficient reference"))
    med <- median(r); mad_s <- D6_MAD_SCALE * median(abs(r - med))
    if (mad_s == 0) return(tibble(airport = x$airport[1], n_reference = n, median = med, mad_s = 0,
                                  lower = min(r), upper = max(r), fence_type = "MAD_s = 0: reference [min, max]"))
    tibble(airport = x$airport[1], n_reference = n, median = med, mad_s = mad_s,
           lower = med - k * mad_s, upper = med + k * mad_s, fence_type = "median +/- 3 x MAD_s")   # no truncation (C12)
  }))
}

# Quarter flag: eligible, fence available, strictly outside (endpoints inside, C12).
flag_quarters <- function(rt, fences) {
  rt |> left_join(select(fences, airport, lower, upper, fence_type), by = "airport") |>
    mutate(quarter_flag = case_when(condition != "eligible"              ~ NA,
                                    fence_type == "insufficient reference" ~ NA,
                                    TRUE                                   ~ R < lower | R > upper))
}

# Era shift: median R over the ELIGIBLE DB1C quarters, against the DB1B fence.
era_shift <- function(rt, fences) {
  bind_rows(lapply(split(rt, rt$airport), function(x) {
    f <- fences[fences$airport == x$airport[1], ]
    d <- x[x$era == "DB1C", ]; e <- d[d$condition == "eligible", ]
    med <- if (nrow(e)) median(e$R) else NA_real_
    verdict <- if (f$fence_type == "insufficient reference") "not evaluable: insufficient DB1B reference"
      else if (!nrow(e)) "not evaluable: no eligible DB1C quarter"
      else if (med < f$lower || med > f$upper) "FLAG: DB1C median outside DB1B fence"
      else "no flag: DB1C median inside DB1B fence"
    tibble(airport = x$airport[1], db1c_quarters = nrow(d), db1c_eligible = nrow(e),
           db1c_not_eligible = paste(glue("{d$period_q[d$condition != 'eligible']} ({d$condition[d$condition != 'eligible']})"), collapse = "; "),
           db1c_median_R = med, lower = f$lower, upper = f$upper, fence_type = f$fence_type, verdict,
           note = "Inside the fence does not establish equivalence, validate expansion factors or resolve V_Yield")
  }))
}

# ---- D6 SJU carrier check (C10: reporting carrier only; partial) ---------------------
norm_code <- function(x) { x <- trimws(as.character(x)); x[is.na(x) | x == ""] <- NA_character_; x }

carrier_check <- function(inb, db1b, target = D6_CARRIER_CHECK) {
  qs <- seq(q_parse(target$first_q), q_parse(target$last_q))
  t <- inb |> filter(CLASS == "F", DEST == target$airport) |> mutate(q = q_of_ym(ym)) |> filter(q %in% qs) |>
    mutate(code = norm_code(UNIQUE_CARRIER)) |>
    group_by(q, code) |> summarise(t100_pax = sum(pax, na.rm = TRUE), .groups = "drop")
  s <- db1b |> filter(OriginState %in% MAINLAND, DestState == "PR", Dest == target$airport,
                      !is.na(Passengers), Passengers > 0) |>
    mutate(q = q_parse(period_q), code = norm_code(RPCarrier)) |> filter(q %in% qs)
  op_available <- "OpCarrier" %in% names(db1b)
  rp_codes <- s |> filter(!is.na(code)) |> distinct(q, code) |> mutate(rp = TRUE)
  detail <- t |> left_join(rp_codes, by = c("q", "code")) |>
    mutate(match_status = case_when(is.na(code) ~ "missing T-100 carrier code (not matched)",
                                    rp %in% TRUE ~ "matched reporting-carrier code",
                                    TRUE ~ "unmatched reporting-carrier code"),
           operating_carrier_match = if (op_available) "available (not used: C10 scope)" else "not available (C10)",
           comparison_population = "DB1B RPCarrier codes among mainland -> SJU records with positive weight, same quarter (C10/C17)") |>
    group_by(q) |> mutate(share_of_t100_pax = t100_pax / sum(t100_pax)) |> ungroup() |>
    transmute(airport = target$airport, period_q = q_label(q), carrier_code = coalesce(code, "<missing>"),
              t100_pax, share_of_t100_pax, match_status, operating_carrier_match, comparison_population) |> arrange(period_q, desc(t100_pax))
  miss_db1b <- s |> group_by(q) |> summarise(db1b_records = n(), db1b_missing_rpcarrier = sum(is.na(code)), .groups = "drop")
  summary <- tibble(q = qs) |>
    left_join(t |> group_by(q) |> summarise(t100_pax = sum(t100_pax), .groups = "drop"), by = "q") |>
    left_join(detail |> mutate(q = q_parse(period_q)) |> group_by(q) |>
                summarise(unmatched_codes = paste(carrier_code[match_status == "unmatched reporting-carrier code"], collapse = ", "),
                          unmatched_reporting_carrier_pax = sum(t100_pax[match_status == "unmatched reporting-carrier code"]),
                          missing_code_t100_pax = sum(t100_pax[match_status == "missing T-100 carrier code (not matched)"]),
                          .groups = "drop"), by = "q") |>
    left_join(miss_db1b, by = "q") |>
    mutate(across(c(t100_pax, unmatched_reporting_carrier_pax, missing_code_t100_pax, db1b_records, db1b_missing_rpcarrier), \(x) coalesce(x, 0)),
           unmatched_reporting_carrier_share = if_else(t100_pax > 0, unmatched_reporting_carrier_pax / t100_pax, NA_real_),
           airport = target$airport, period_q = q_label(q),
           investigation_status = "PARTIAL (C10): reporting-carrier match only; operating-carrier match not possible") |>
    select(airport, period_q, t100_pax, unmatched_codes, unmatched_reporting_carrier_pax, unmatched_reporting_carrier_share,
           missing_code_t100_pax, db1b_records, db1b_missing_rpcarrier, investigation_status)
  list(detail = detail, summary = summary)
}

# =============================================================================
# Orchestration
# =============================================================================
run_s8 <- function(out = "outputs/phase0b", read_fun = read_cache, t100_dir = "data/raw/t100",
                   reg_file = REGISTER_FILE, db1b_prov_file = DB1B_PROV_FILE, db1c_prov_file = DB1C_PROV_FILE,
                   verify_raw_zips = FALSE, quiet = FALSE) {
  t0 <- Sys.time(); dir_create(out)
  say <- function(...) if (!quiet) message(...)
  # No stale S8 output survives a run: earlier tables, report and failure evidence are removed first.
  stale <- dir_ls(out, regexp = "/s8_[^/]*$", recurse = FALSE)
  if (length(stale)) { file_delete(stale[!dir_exists(stale)]); if (any(dir_exists(stale))) dir_delete(stale[dir_exists(stale)]) }
  failed <- list()                                                   # failure evidence (C15), kept apart from results
  note_fail <- function(what, d) if (nrow(d)) failed[[length(failed) + 1]] <<- mutate(d, across(everything(), as.character), failed_check = what, .before = 1)
  checks <- list(); add <- function(x) checks[[length(checks) + 1]] <<- x
  reg <- read_register(reg_file)

  # ---- Survey sources: DB1C (D3, as S6) ----
  qframe <- db1c_quarter_frame(DB1C_FIRST_MONTH, DB1C_EXPECTED_LATEST)
  msrc   <- db1c_month_sources(DB1C_FIRST_MONTH, DB1C_EXPECTED_LATEST, read_prov(db1c_prov_file), reg, verify_raw_zips = verify_raw_zips)
  qstat  <- db1c_quarter_status(qframe, msrc)
  add(chk("S8-B00", "Custody (C9)", "How raw DB1C zip custody is established in this run", FALSE, NA,
          if (verify_raw_zips) "raw zips re-hashed in this run" else "raw zips NOT re-hashed; inherited from S5 (S5-C01) and the S6/S7 run"))
  bad_m <- filter(msrc, !source_ok); note_fail("S8-B01", select(bad_m, period, issue))
  add(chk("S8-B01", "Completeness / D3", "Every DB1C reporting month in the frozen boundary has a validated, unchanged cache", TRUE,
          !nrow(bad_m), if (nrow(bad_m)) paste(glue("{bad_m$period}: {bad_m$issue}"), collapse = "; ") else glue("{nrow(msrc)}/{nrow(msrc)} months")))
  say("S8: reading DB1C caches ...")
  db1c <- list(); bad_int <- 0
  for (i in which(msrc$source_ok)) {
    a <- assign_db1c_reporting_quarter(read_fun(msrc$cache_file[i]), msrc$ym[i])
    bad_int <- bad_int + a$rpquarter_mismatch + a$month_mismatch + a$mktid_mismatch + (!a$mktid_is_character)
    db1c[[length(db1c) + 1]] <- a$data |> transmute(era = "DB1C", period_q, Origin, Dest, OriginState, DestState, Passengers = as.numeric(Passengers))
  }
  db1c <- bind_rows(db1c)
  if (bad_int > 0) note_fail("S8-B02", tibble(period = "DB1C caches", issue = glue("{bad_int} reporting-period / MktID disagreements")))
  add(chk("S8-B02", "Integrity / D3", "DB1C reporting-quarter assignment integrity (RpQuarter/RpMonth, file month, MktID text prefix)", TRUE,
          bad_int == 0, glue("{bad_int} disagreements")))

  # ---- DB1B ----
  say("S8: reading DB1B caches ...")
  db1b_q <- seq(q_parse(DB1B_FIRST_QUARTER), q_parse(DB1B_LAST_QUARTER))
  bprov <- read_prov(db1b_prov_file)
  bsrc <- bind_rows(lapply(q_label(db1b_q), function(per) {
    p <- if (nrow(bprov)) bprov[bprov$source == "DB1B" & bprov$period == per, , drop = FALSE] else bprov
    issue <- if (nrow(p) != 1) "no provenance row" else if (p$processing_version != DB1B_PROCESSING_VERSION) "processing version"
      else if (!file_exists(p$local_file)) "cache missing" else if (prov_md5(p$local_file) != p$cache_md5) "cache checksum changed" else NA_character_
    tibble(era = "DB1B", period_q = per, source_ok = is.na(issue), issue = coalesce(issue, ""), file = if (nrow(p) == 1) p$local_file else NA_character_)
  }))
  bad_b <- filter(bsrc, !source_ok); note_fail("S8-B03", select(bad_b, period = period_q, issue))
  add(chk("S8-B03", "Completeness / custody", "Every DB1B quarter 2010Q1-2025Q2 has a validated, unchanged cache", TRUE,
          !nrow(bad_b), if (nrow(bad_b)) paste(glue("{bad_b$period_q}: {bad_b$issue}"), collapse = "; ") else glue("{nrow(bsrc)}/{nrow(bsrc)} quarters")))
  db1b <- bind_rows(lapply(bsrc$file[bsrc$source_ok], function(f) {
    d <- read_fun(f)
    d |> select(any_of(c("Year", "Quarter", "Origin", "Dest", "OriginState", "DestState", "Passengers", "RPCarrier", "OpCarrier"))) |>
      mutate(era = "DB1B", period_q = sprintf("%dQ%d", as.integer(Year), as.integer(Quarter)), Passengers = as.numeric(Passengers),
             across(any_of(c("RPCarrier", "OpCarrier")), as.character)) |> select(-Year, -Quarter)
  }))

  # ---- T-100 ----
  say("S8: scanning T-100 history ...")
  t100_files <- dir_ls(t100_dir, regexp = "/T100_[0-9]{4}\\.csv$", recurse = FALSE)
  cust <- vapply(t100_files, function(f) verify_registered(f, reg_file)$ok, logical(1))
  add(chk("S8-B04", "Custody", "Every T-100 file used is registered and unchanged", TRUE, length(t100_files) > 0 && all(cust),
          if (all(cust)) glue("{length(t100_files)} files") else paste(path_file(t100_files[!cust]), collapse = ", ")))
  note_fail("S8-B04", tibble(period = path_file(t100_files[!cust]), issue = vapply(t100_files[!cust], function(f) verify_registered(f, reg_file)$status, character(1))))
  scans <- lapply(t100_files[cust], scan_t100_file)
  mstat <- t100_month_status(bind_rows(lapply(scans, `[[`, "month_rows")), ym_parse(T100_FIRST_MONTH), ym_parse(T100_EXPECTED_LATEST))
  inb <- t100_inbound(bind_rows(lapply(scans, `[[`, "inscope"))); rm(scans)
  badt <- filter(mstat, status != "complete"); note_fail("S8-B05", tibble(period = ym_lab(badt$ym), issue = badt$status))
  add(chk("S8-B05", "Completeness", "Every T-100 month 2010-01 to the frozen boundary complete", TRUE, !nrow(badt),
          if (nrow(badt)) paste(glue("{ym_lab(badt$ym)} {badt$status}"), collapse = "; ") else glue("{nrow(mstat)}/{nrow(mstat)} months")))
  disc <- discover_airports(inb)
  add(chk("S8-B06", "§2 discovery", "Airports from the full T-100 history (same rule as S7)", TRUE, length(disc$qualifying) > 0,
          paste(disc$qualifying, collapse = ", ")))

  if (any_blocking_fail(checks)) return(finish_s8(checks, out, t0, verify_raw_zips, failed))   # fail closed (C15)

  # ---- Ratio table ----
  quarters <- bind_rows(tibble(era = "DB1B", q = db1b_q),
                        tibble(era = "DB1C", q = qstat$q[qstat$boundary_class == "fare quarter"])) |> mutate(period_q = q_label(q))
  survey_src <- bind_rows(select(bsrc, era, period_q, source_ok),
                          qstat |> filter(boundary_class == "fare quarter") |> transmute(era = "DB1C", period_q, source_ok = status == "complete"))
  num <- survey_numerator(bind_rows(select(db1b, era, period_q, Origin, Dest, OriginState, DestState, Passengers), db1c), disc$qualifying)
  dn  <- t100_denominator(inb, disc$qualifying)
  rt  <- ratio_table(disc$qualifying, quarters, num, dn$den, survey_src, mstat)
  dup <- rt |> count(airport, era, period_q) |> filter(n > 1)
  add(chk("S8-B07", "Integrity", "Complete ratio table: every airport x D6 quarter exactly once", TRUE,
          nrow(rt) == length(disc$qualifying) * nrow(quarters) && !nrow(dup),
          glue("{nrow(rt)} rows = {length(disc$qualifying)} airports x {nrow(quarters)} quarters (2026Q3 incomplete, excluded)")))
  add(chk("S8-B08", "Integrity", "Preregistered constants: 9 shock quarters; reference 2013Q1-2025Q2; k = 10 / 2.5", TRUE,
          length(D6_SHOCK_Q) == 9 && identical(unname(D6_EXPANSION), c(10, 2.5)), paste(q_label(D6_SHOCK_Q), collapse = ",")))

  if (any_blocking_fail(checks)) {
    if (nrow(dup)) note_fail("S8-B07", tibble(period = glue("{dup$airport} {dup$period_q}"), issue = "duplicated"))
    if (nrow(rt) != length(disc$qualifying) * nrow(quarters)) note_fail("S8-B07", tibble(period = "ratio table", issue = glue("{nrow(rt)} rows")))
    return(finish_s8(checks, out, t0, verify_raw_zips, failed))
  }

  # ---- Diagnostics (never blocking) ----
  cond <- rt |> count(condition)
  add(chk("S8-D01", "D6 / C5", "Airport-quarter conditions (kept distinct)", FALSE, NA, paste(glue("{cond$condition}: {cond$n}"), collapse = "; ")))
  inc <- filter(rt, cross_source_inconsistency)
  add(chk("S8-D02", "D6 / A2", "Survey passengers > 0 where T-100 shows no service or zero passengers (kept; not imputed)", FALSE, NA,
          if (nrow(inc)) paste(glue("{inc$airport} {inc$period_q}: {inc$survey_sampled} sampled ({inc$condition})"), collapse = "; ") else "none"))
  dd <- filter(rt, denominators_differ)
  add(chk("S8-D03", "C11", "Primary denominator (all class F) vs seats > 0 alternative", FALSE, NA,
          glue("{nrow(dd)} airport-quarters differ; {nrow(dn$zero_seat_rows)} class-F rows with zero seats and passengers > 0")))
  fences <- reference_fences(rt)
  add(chk("S8-D04", "D6 fence", "DB1B reference fence per airport (median +/- 3 x MAD_s)", FALSE, NA,
          paste(glue("{fences$airport}: n={fences$n_reference}; {fences$fence_type}; [{signif(fences$lower, 4)}, {signif(fences$upper, 4)}]"), collapse = "; ")))
  rt <- flag_quarters(rt, fences)
  fl <- filter(rt, quarter_flag %in% TRUE)
  add(chk("S8-D05", "D6 quarter flags", "Eligible quarters strictly outside their airport's fence (investigate; never excluded)", FALSE, NA,
          if (nrow(fl)) paste(glue("{fl$airport} {fl$period_q}"), collapse = ", ") else "none"))
  es <- era_shift(rt, fences)
  add(chk("S8-D06", "D6 era shift", "Median R of eligible DB1C quarters vs DB1B fence", FALSE, NA,
          paste(glue("{es$airport}: {es$verdict} (n={es$db1c_eligible})"), collapse = "; ")))
  cc <- carrier_check(inb, db1b)
  tr <- rt |> filter(airport == D6_CARRIER_CHECK$airport, q >= q_parse(D6_CARRIER_CHECK$first_q), q <= q_parse(D6_CARRIER_CHECK$trend_last_q)) |>
    select(airport, period_q, condition, survey_expanded, t100_pax, R, in_reference, quarter_flag)
  add(chk("S8-D07", "D6 SJU (a)-(b), C10 PARTIAL", "Unmatched reporting-carrier codes and share of T-100 passengers, SJU 2010Q1-2012Q4 (not 'carriers absent from DB1B')", FALSE, NA,
          paste(glue("{cc$summary$period_q}: {sprintf('%.2f%%', 100 * cc$summary$unmatched_reporting_carrier_share)}"), collapse = "; ")))
  add(chk("S8-D08", "D6 SJU (c)", "R trend SJU 2010Q1-2013Q4", FALSE, NA,
          paste(glue("{tr$period_q}: {ifelse(is.na(tr$R), tr$condition, sprintf('%.3f', tr$R))}"), collapse = "; ")))

  write_csv(rt |> select(-q), path(out, "s8_ratio.csv"))
  write_csv(fences, path(out, "s8_fences.csv"))
  write_csv(es, path(out, "s8_era_shift.csv"))
  write_csv(inc |> select(airport, era, period_q, condition, survey_records, survey_sampled, survey_expanded, t100_f_rows, t100_pax),
            path(out, "s8_inconsistencies.csv"))
  write_csv(dn$zero_seat_rows, path(out, "s8_zero_seat_class_f_rows.csv"))
  write_csv(cc$detail, path(out, "s8_sju_carriers.csv"))
  write_csv(cc$summary, path(out, "s8_sju_carrier_summary.csv"))
  write_csv(tr, path(out, "s8_sju_trend.csv"))
  finish_s8(checks, out, t0, verify_raw_zips)
}

any_blocking_fail <- function(checks) any(vapply(checks, function(x) isTRUE(x$blocking) && x$status == "FAIL", logical(1)))

# C15 fail-closed: after a blocking failure only the report, the check list and the
# failure evidence (in its own folder, s8_failed_run/) are written. No ratio,
# fence, flag, era-shift, inconsistency or carrier table is produced.
finish_s8 <- function(checks, out, t0, verify_raw_zips, failed = list()) {
  res <- bind_rows(checks)
  write_csv(res, path(out, "s8_checks.csv"))
  bf <- filter(res, blocking, status == "FAIL")
  if (nrow(bf)) {
    fd <- path(out, "s8_failed_run"); dir_create(fd)
    ev <- if (length(failed)) bind_rows(failed) else tibble(failed_check = bf$id, period = "", issue = bf$detail)
    write_csv(ev, path(fd, "failure_evidence.csv"))
  }
  verdict <- if (nrow(bf)) "FAIL — blocking (custody/completeness/integrity) checks not passed" else "PASS — all blocking checks passed (D6 diagnostics are non-blocking)"
  md <- c("# PGH · Phase 0B S8 cross-source reconciliation diagnostic (D6)", "",
          glue("Generated {format(Sys.time(), '%Y-%m-%d %H:%M %Z')} by R/06_phase0b_s8.R ({S8_VERSION}; {round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min; raw zips re-hashed: {verify_raw_zips})."),
          "Criteria: `decisions/2026-12-11_phase0b_preregistration.md` D6, C5; `decisions/2026-12-11_s8_implementation_decisions.md` C10–C14.", "",
          "**Diagnostic only.** R = expanded survey passengers / T-100 class-F passengers. R = 1 is not a target; stability is the question. ",
          "A DB1C median inside the DB1B fence does not establish equivalence, validate the expansion factors or resolve `V_Yield` (UNRESOLVED). ",
          "**C10 deviation:** carrier matching uses the DB1B reporting carrier only, among mainland -> SJU DB1B records with positive weight; an unmatched code does not mean the carrier is absent from DB1B. The SJU carrier investigation is PARTIAL. No fare column is read.", "",
          if (nrow(bf)) "**Fail-closed (C15):** a blocking check failed, so no reconciliation table was produced. Failure evidence: `s8_failed_run/failure_evidence.csv`." else NULL, "",
          glue("## Verdict: {verdict}"), "",
          "| ID | Decision | Check | Blocking | Status | Detail |", "|---|---|---|---|---|---|",
          glue("| {res$id} | {res$decision} | {res$check} | {ifelse(res$blocking, 'yes', 'no')} | {res$status} | {gsub('\\\\|', '/', res$detail)} |"))
  writeLines(md, path(out, "s8_report.md"))
  list(checks = res, blocking_fail = nrow(bf) > 0, verdict = verdict)
}
