# =============================================================================
# PGH · Phase 4 data contract — shared functions (P4-1)
# "R computes, D3 draws": every number the page shows is computed here.
# Public tier: BTS T-100 only (p1_access_monthly, p1_capacity_seasonality) plus
# schematic fare stand-ins. Restricted tier: see R/16_phase4_export_restricted.R.
# No frozen artifact is modified; inputs are read-only.
# =============================================================================
suppressPackageStartupMessages({
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Package 'jsonlite' is required: install.packages('jsonlite')")
  library(dplyr); library(readr)
})

P4_SCHEMA_VERSION <- "1.0.0"
P4_UNITS <- c("ISLAND-WIDE", "SJU", "BQN", "PSE")
P4_LABELS <- c("ISLAND-WIDE" = "Island-wide", SJU = "San Juan (SJU)", BQN = "Aguadilla (BQN)", PSE = "Ponce (PSE)")
P4_WIN_ACCESS <- list(start = 2010:2012, end = 2023:2025)          # prereg rev. 4
P4_WIN_FARE   <- list(start = "2010Q1-2012Q4", end = "2022Q3-2025Q2", data_end = "2025Q2")

# Frozen Stage B values (T-100, public) — independent of the Stage B files, so the
# export is checked twice on the laptop (constants + files) and once in the cloud.
P4_FROZEN <- list(
  seats_chg  = c("ISLAND-WIDE" = 0.6327290947924096, SJU = 0.6460172113686293, BQN = 0.5633579879498738, PSE = 0.36125523012552296),
  orig_start = c("ISLAND-WIDE" = 19, SJU = 19, BQN = 4, PSE = 2),
  orig_end   = c("ISLAND-WIDE" = 30.5, SJU = 30.5, BQN = 5, PSE = 2),
  amp_chg    = c("ISLAND-WIDE" = 0.14807092008431155, SJU = 0.16711564136444634, BQN = -0.21761285417459963, PSE = 0.6794453521858774),
  dep_start  = c("ISLAND-WIDE" = 26218, SJU = 23654, BQN = 1748, PSE = 802),
  dep_chg_1dp = c("ISLAND-WIDE" = 44.9, SJU = 46.5, BQN = 38.3, PSE = 15.7),
  outcomes = c("H1|price" = "Not supported", "H2|access" = "Not supported",
               "H3|seasonality|ISLAND-WIDE" = "Supported", "H3|seasonality|SJU" = "Supported",
               "H3|seasonality|BQN" = "Limited support", "H3|seasonality|PSE" = "Limited support",
               "H0|price|ISLAND-WIDE" = "Limited support", "H0|price|SJU" = "Supported", "H0|price|BQN" = "Supported", "H0|price|PSE" = "Supported",
               "H0|access" = "Supported", "H0|seasonality" = "Not supported"))

# Keys that may never appear in a public file outside fares_synthetic.json (fail closed).
P4_FARE_KEY_PATTERN <- "(fare|median_real|mrsd|price|usd|dollar|yield|p25|p75|iqr)"

p4_read_inputs <- function(processed_dir) {
  am <- read_csv(file.path(processed_dir, "p1_access_monthly.csv"), show_col_types = FALSE, col_types = cols(month = "c")) |>
    mutate(year = as.integer(substr(month, 1, 4)), mo = as.integer(substr(month, 6, 7)))
  cs <- read_csv(file.path(processed_dir, "p1_capacity_seasonality.csv"), show_col_types = FALSE)
  stopifnot(setequal(unique(am$unit), P4_UNITS), setequal(unique(cs$unit), P4_UNITS))
  # input must be T-100 only: no fare columns may be present
  stopifnot(!any(grepl(P4_FARE_KEY_PATTERN, c(names(am), names(cs)), ignore.case = TRUE)))
  list(am = am, cs = cs)
}

p4_window <- function(x, years, yr) median(x[yr %in% years])

p4_compute_public <- function(inp) {
  am <- inp$am; cs <- inp$cs
  annual <- am |> filter(year <= 2025) |> group_by(unit, year) |>
    summarise(seats = sum(seats), departures = sum(departures_performed), .groups = "drop")
  amp <- cs |> group_by(unit, year) |> summarise(gap = max(seasonal_ratio) - min(seasonal_ratio), .groups = "drop")
  units <- lapply(P4_UNITS, function(u) {
    a <- annual[annual$unit == u, ]; m <- am[am$unit == u, ]; g <- amp[amp$unit == u, ]
    win <- function(v, yr) c(start = p4_window(v, P4_WIN_ACCESS$start, yr), end = p4_window(v, P4_WIN_ACCESS$end, yr))
    s <- win(a$seats, a$year); d <- win(a$departures, a$year); o <- win(m$nonstop_origins, m$year); gp <- win(g$gap, g$year)
    list(unit = u, label = unname(P4_LABELS[u]),
         seats = list(start = s[["start"]], end = s[["end"]], change = s[["end"]] / s[["start"]] - 1),
         departures = list(start = d[["start"]], end = d[["end"]], change = d[["end"]] / d[["start"]] - 1),
         nonstop_origins = list(start = o[["start"]], end = o[["end"]], change = if (o[["start"]] > 0) o[["end"]] / o[["start"]] - 1 else NA_real_),
         seasonal_gap = list(start = gp[["start"]], end = gp[["end"]], change = gp[["end"]] / gp[["start"]] - 1))
  })
  names(units) <- P4_UNITS
  cyc <- cs |> filter(unit == "ISLAND-WIDE", year %in% c(P4_WIN_ACCESS$start, P4_WIN_ACCESS$end)) |>
    mutate(window = ifelse(year %in% P4_WIN_ACCESS$start, "start", "end")) |>
    group_by(window, month) |> summarise(share_of_average_month = median(seasonal_ratio), .groups = "drop") |> arrange(window, month)
  list(units = units, cycle = cyc)
}

p4_assert_frozen <- function(pub) {
  tol <- 1e-12
  for (u in P4_UNITS) { x <- pub$units[[u]]
    stopifnot(abs(x$seats$change - P4_FROZEN$seats_chg[[u]]) < tol,
              x$nonstop_origins$start == P4_FROZEN$orig_start[[u]], x$nonstop_origins$end == P4_FROZEN$orig_end[[u]],
              abs(x$seasonal_gap$change - P4_FROZEN$amp_chg[[u]]) < tol,
              x$departures$start == P4_FROZEN$dep_start[[u]],
              round(x$departures$change * 100, 1) == P4_FROZEN$dep_chg_1dp[[u]]) }
  stopifnot(abs(pub$units[["ISLAND-WIDE"]]$seasonal_gap$start - 0.4297) < 5e-5, abs(pub$units[["ISLAND-WIDE"]]$seasonal_gap$end - 0.4934) < 5e-5,
            nrow(pub$cycle) == 24)
  invisible(TRUE)
}

# Cross-check against the frozen Stage B files (laptop). Reads fare rows only to
# take the SIGN of the T1a change; no fare value leaves this function.
p4_crosscheck_stage_b <- function(pub, stage_b_dir) {
  as_ <- read_csv(file.path(stage_b_dir, "p2b_assessments.csv"), show_col_types = FALSE)
  se <- read_csv(file.path(stage_b_dir, "p2b_secondary.csv"), show_col_types = FALSE)
  oc <- read_csv(file.path(stage_b_dir, "p2b_outcomes.csv"), show_col_types = FALSE)
  rel <- function(a, b) abs(a - b) <= 1e-9 * max(1, abs(b))
  chk <- function(df, meas, field) for (u in P4_UNITS) { r <- df[df$unit == u & df$measure == meas, ]; stopifnot(nrow(r) == 1)
    x <- pub$units[[u]][[field]]; stopifnot(rel(x$start, r$start_value), rel(x$end, r$end_value)) }
  chk(as_, "T2a seats", "seats"); chk(as_, "T2b nonstop origins", "nonstop_origins")
  chk(as_, "T3a capacity relative amplitude", "seasonal_gap"); chk(se, "T2c departures performed", "departures")
  t1a <- as_[as_$measure == "T1a F1 window median", c("unit", "change")]
  stopifnot(nrow(t1a) == 4, all(t1a$change < 0))   # F1: lower at every unit (sign only)
  get <- function(h, d, u) oc$outcome[oc$hypothesis == h & oc$dimension == d & oc$unit == u]
  for (u in P4_UNITS) stopifnot(get("H1", "price", u) == "Not supported", get("H2", "access", u) == "Not supported",
                                 get("H3", "seasonality", u) == P4_FROZEN$outcomes[[paste0("H3|seasonality|", u)]],
                                 get("H0", "price", u) == P4_FROZEN$outcomes[[paste0("H0|price|", u)]],
                                 get("H0", "access", u) == "Supported", get("H0", "seasonality", u) == "Not supported")
  "passed"
}

p4_build_files <- function(pub, crosscheck) {
  iw <- pub$units[["ISLAND-WIDE"]]
  oc <- P4_FROZEN$outcomes
  summary <- list(schema_version = P4_SCHEMA_VERSION, tier = "public",
    windows = list(access = "2010-2012 vs 2023-2025", fares = "2010-2012 vs mid-2022 to mid-2025", fare_seasonality = "2010-2012 vs 2022-2024", fare_data_end = P4_WIN_FARE$data_end),
    price = list(direction = "lower", units = P4_UNITS, island_wide_support = oc[["H0|price|ISLAND-WIDE"]], airports_support = "Supported",
                 route_mix_established = FALSE),
    access = list(seats_change = iw$seats$change, nonstop_origins_change = iw$nonstop_origins$change),
    timing = list(gap_start = iw$seasonal_gap$start, gap_end = iw$seasonal_gap$end, gap_change = iw$seasonal_gap$change,
                  fare_seasonality = list(`ISLAND-WIDE` = "more uneven", SJU = "more uneven", BQN = "more uneven", PSE = "less uneven"),
                  h3 = list(`ISLAND-WIDE` = oc[["H3|seasonality|ISLAND-WIDE"]], SJU = oc[["H3|seasonality|SJU"]], BQN = oc[["H3|seasonality|BQN"]], PSE = oc[["H3|seasonality|PSE"]])))
  strip <- function(u, f) pub$units[[u]][[f]]
  access <- list(schema_version = P4_SCHEMA_VERSION, tier = "public", source = "BTS T-100 Domestic Segment, mainland US to Puerto Rico, scheduled passenger service",
    windows = list(start = "2010-2012", end = "2023-2025", statistic = "median of the window (annual totals for seats and departures; monthly counts for nonstop origins)"),
    units = lapply(P4_UNITS, function(u) list(unit = u, label = unname(P4_LABELS[u]), seats = strip(u, "seats"), departures = strip(u, "departures"), nonstop_origins = strip(u, "nonstop_origins"))))
  gap <- list(schema_version = P4_SCHEMA_VERSION, tier = "public",
    definition = "busiest minus leanest month of scheduled seats, each as a share of that year's average month; window median; change is relative, not percentage points",
    units = lapply(P4_UNITS, function(u) c(list(unit = u, label = unname(P4_LABELS[u])), strip(u, "seasonal_gap"))))
  cyc <- list(schema_version = P4_SCHEMA_VERSION, tier = "public", unit = "ISLAND-WIDE",
    definition = "scheduled seats in each month as a share of that year's average month; median of the three window years",
    windows = list(start = "2010-2012", end = "2023-2025"),
    months = lapply(1:12, function(m) list(month = m, start = pub$cycle$share_of_average_month[pub$cycle$window == "start" & pub$cycle$month == m],
                                              end = pub$cycle$share_of_average_month[pub$cycle$window == "end" & pub$cycle$month == m])))
  syn <- list(schema_version = P4_SCHEMA_VERSION, tier = "public", synthetic = TRUE,
    notice = "Synthetic illustration: direction only. Not real fares; no values, scale or magnitude (Phase 3 disclosure rule R3).",
    windows = list(start = "2010-2012", end = "mid-2022 to mid-2025", data_end = P4_WIN_FARE$data_end),
    p1a = list(rows = as.list(P4_UNITS), schematic_start = 110, schematic_end = 90),
    p1b = list(line = list(list(t = 2010, v = 100), list(t = 2025.47, v = 82))),
    direction = "lower")
  list(summary.json = summary, access_windows.json = access, seasonal_gap.json = gap, seasonality_cycle.json = cyc, fares_synthetic.json = syn,
       .crosscheck = crosscheck)
}

p4_write_public <- function(files, out_dir, source_note) {
  out_dir <- normalizePath(out_dir, mustWork = TRUE)
  stopifnot(basename(out_dir) == "data", basename(dirname(out_dir)) == "site")      # public tier writes only to site/data
  data_files <- files[names(files) != ".crosscheck"]
  for (nm in names(data_files)) {
    jsonlite::write_json(data_files[[nm]], file.path(out_dir, nm), auto_unbox = TRUE, digits = NA, pretty = TRUE, null = "null", na = "null")
  }
  md5 <- tools::md5sum(file.path(out_dir, names(data_files)))
  manifest <- list(schema_version = P4_SCHEMA_VERSION, tier = "public", generated_by = "R/15_phase4_export_public.R",
    source = source_note, stage_b_crosscheck = files$.crosscheck, fare_mode = "synthetic",
    files = lapply(names(data_files), function(nm) list(file = nm, md5 = unname(md5[file.path(out_dir, nm)]))))
  jsonlite::write_json(manifest, file.path(out_dir, "manifest.json"), auto_unbox = TRUE, pretty = TRUE)
  invisible(file.path(out_dir, c(names(data_files), "manifest.json")))
}

# Fail-closed scan: a fare-like key in a public, non-synthetic file may carry only
# text or logical values (directions, labels, windows), never a number.
p4_has_number <- function(x) if (is.list(x)) any(vapply(x, p4_has_number, logical(1))) else is.numeric(x)
p4_fare_keys <- function(obj, path = "") {
  if (!is.list(obj)) return(character())
  nms <- names(obj); hits <- character()
  for (i in seq_along(obj)) { k <- if (is.null(nms)) "" else nms[i]; p <- paste0(path, "/", k)
    if (nzchar(k) && grepl(P4_FARE_KEY_PATTERN, k, ignore.case = TRUE) && p4_has_number(obj[[i]])) hits <- c(hits, p)
    hits <- c(hits, p4_fare_keys(obj[[i]], p)) }
  hits
}
