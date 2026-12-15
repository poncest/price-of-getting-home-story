# =============================================================================
# PGH · Phase 5 (W2) — cleared fare tier export (canonical)
# Writes ONLY the fare statistics the owner cleared in decision P5-W1-20261213
# (decisions/2026-12-13_phase5_disclosure.md; table contract/fare_disclosure_P5-W1.csv):
#   C1  window medians and change, all four units   (whole dollars; whole percent)
#   C2  island-wide quarterly medians 2010Q1-2025Q2  (whole dollars)
#   C4  fare seasonality (MRSD): values island-wide and SJU (one-decimal percent;
#       change whole percent); direction only at BQN and PSE
#   C6  (PGH_12; disclosure record §5b) DX1 same-route COUNTS and cohort coverage,
#       island-wide and SJU only: eligible / lower / higher / unchanged routes and
#       coverage of sampled passengers (whole percent per window). The DX1 `change`
#       column (passenger-weighted median = one identifiable market's ratio) and the
#       band are never read into the output. BQN and PSE counts are not cleared.
# Not cleared and never written: C3 airport quarterly medians, C5 fixed-basket
# indices, any DB1C value. Only ROUNDED display values leave this script, so the
# public tier holds no full-precision fare value.
#
# Outputs:
#   site/data/fares_cleared.json        public tier (allowlisted)
#   contract/fares_cleared_list.json    the cleared list the fail-closed check compares against
#   site/data/manifest.json             updated: fare_mode "cleared", decision ID, list MD5;
#                                       fares_synthetic.json archived to design/phase4_archive/
# Order: run R/15_phase4_export_public.R first (it rewrites the manifest), then this script.
# Independent check: node tools/fares_cleared.mjs (separate re-derivation; must pass).
# R8 broadest reading: pass-through and rounding only; no mean, maximum or minimum.
#
# Usage (repo root, laptop):
#   Rscript R/17_phase5_export_cleared.R
# =============================================================================
suppressPackageStartupMessages({ library(readr); library(jsonlite) })

DECISION_ID <- "P5-W1-20261213"
DECISION_TABLE <- "contract/fare_disclosure_P5-W1.csv"
CLEARED_LIST <- "contract/fares_cleared_list.json"
SITE_FILE <- "site/data/fares_cleared.json"
UNITS <- c("ISLAND-WIDE", "SJU", "BQN", "PSE")
LABELS <- c("ISLAND-WIDE" = "Island-wide", SJU = "San Juan (SJU)", BQN = "Aguadilla (BQN)", PSE = "Ponce (PSE)")

# Half-up rounding (identical to tools/fares_cleared.mjs; base round() is half-to-even)
round_hu <- function(x, d = 0) floor(x * 10^d + 0.5) / 10^d

dec <- read_csv(DECISION_TABLE, show_col_types = FALSE, col_types = cols(.default = "c"))
stopifnot(nrow(dec) > 0, all(dec$decision_id == DECISION_ID))
st <- function(cand, unit) { r <- dec[dec$candidate == cand & dec$unit == unit, ]; if (nrow(r) != 1) stop("decision table: no unique row ", cand, "/", unit); r }
for (u in UNITS) stopifnot(st("C1", u)$status == "cleared")
stopifnot(st("C2", "ISLAND-WIDE")$status == "cleared")
for (u in c("SJU", "BQN", "PSE")) stopifnot(st("C3", u)$status == "not cleared")
for (cnd in c("C5", "DB1C")) stopifnot(st(cnd, "ALL")$status == "not cleared")
C6_UNITS <- c("ISLAND-WIDE", "SJU")
for (u in C6_UNITS) stopifnot(st("C6", u)$status == "cleared", st("C6", u)$display == "counts and coverage")

as_ <- read_csv("outputs/phase2/stage_b/B1/p2b_assessments.csv", show_col_types = FALSE)
row_of <- function(meas, u) { r <- as_[as_$measure == meas & as_$unit == u, ]; if (nrow(r) != 1) stop("Stage B: ", meas, "/", u); r }

c1 <- lapply(UNITS, function(u) {
  r <- row_of("T1a F1 window median", u)
  stopifnot(r$change < 0, abs(r$end_value / r$start_value - 1 - r$change) < 1e-9)
  list(unit = u, label = unname(LABELS[u]), start_usd = round_hu(r$start_value), end_usd = round_hu(r$end_value), change_pct = round_hu(r$change * 100))
})

cells <- read_csv("data/processed/p1_fare_cells.csv", show_col_types = FALSE)
q <- cells[cells$unit == "ISLAND-WIDE" & cells$era == "DB1B" & cells$computed & cells$fare_status == "supported", c("period_q", "median_real")]
q <- q[order(q$period_q), ]
stopifnot(nrow(q) == 62, q$period_q[1] == "2010Q1", q$period_q[nrow(q)] == "2025Q2")
c2 <- lapply(seq_len(nrow(q)), function(i) list(period_q = q$period_q[i], usd = round_hu(q$median_real[i])))

c4 <- lapply(UNITS, function(u) {
  r <- row_of("T3b fare MRSD", u); d <- st("C4", u)
  dir <- if (r$direction > 0) "more uneven" else if (r$direction < 0) "less uneven" else "no material change"
  if (d$status == "cleared" && d$display == "values")
    return(list(unit = u, label = unname(LABELS[u]), direction = dir, start_pct = round_hu(r$start_value * 100, 1), end_pct = round_hu(r$end_value * 100, 1), change_pct = round_hu(r$change * 100)))
  stopifnot(d$display == "direction only")
  list(unit = u, label = unname(LABELS[u]), direction = dir)
})

coh <- read_csv("outputs/phase5/dx/dx1_market_cohort.csv", show_col_types = FALSE,
                col_select = c("unit", "id", "markets", "markets_lower", "markets_higher", "markets_unchanged"))
cov <- read_csv("outputs/phase5/dx/dx1_coverage.csv", show_col_types = FALSE,
                col_select = c("unit", "side", "coverage_primary"))
c6 <- lapply(C6_UNITS, function(u) {
  r <- coh[coh$id == "DX1-P" & coh$unit == u, ]
  stopifnot(nrow(r) == 1, r$markets_lower + r$markets_higher + r$markets_unchanged == r$markets)
  cs <- cov$coverage_primary[cov$unit == u & cov$side == "start"]; ce <- cov$coverage_primary[cov$unit == u & cov$side == "end"]
  stopifnot(length(cs) == 1, length(ce) == 1, cs > 0, cs <= 1, ce > 0, ce <= 1)
  list(unit = u, label = unname(LABELS[u]), eligible_routes = r$markets, routes_lower = r$markets_lower,
       routes_higher = r$markets_higher, routes_unchanged = r$markets_unchanged,
       coverage_start_pct = round_hu(cs * 100), coverage_end_pct = round_hu(ce * 100))
})

values <- list(
  c1 = list(windows = list(start = "2010Q1-2012Q4", end = "2022Q3-2025Q2"), units = c1),
  c2 = list(unit = "ISLAND-WIDE", data_end = "2025Q2", quarters = c2),
  c4 = list(windows = list(start = "2010-2012", end = "2022-2024"), units = c4),
  c6 = list(windows = list(start = "2010Q1-2012Q4", end = "2022Q3-2025Q2"), check = "DX1 same-route reconciliation (supplementary)", units = c6))

quals <- list(
  "Q-PERIOD" = "Fare data end in 2025Q2 (mid-2025); nothing here describes fares after that.",
  "Q-MEASURE" = "Median fare paid on mainland-Puerto Rico tickets in the DB1B 10% survey sample, inflation-adjusted to 2024 dollars; taxes included, bag and seat fees excluded.",
  "Q-WINDOWS" = "A comparison of two windows: 2010-12 and mid-2022 to mid-2025.",
  "Q-ROUTEMIX" = "The data do not establish how much of the fall reflects a change in which markets travellers flew.",
  "Q-IW-LIMITED" = "Island-wide, support for the broader price conclusion is limited: it holds under some ways of screening the survey data but not others.",
  "Q-NOT-AFFORDABILITY" = "Not a measure of affordability: there are no income data.",
  "Q-SMALL" = "Smaller airport: fewer observations.",
  "Q-PSE-OBSERVED" = "Ponce: observed median only.",
  "Q-PATH-UNTESTED" = "Only the two windows were compared; the quarterly path between them was not tested.",
  "Q-NO-EXTREMES" = "No highest, lowest or average quarterly fare is reported.",
  "Q-QUARTERLY" = "Quarterly resolution: the typical distance of a quarter's median fare from its annual level.",
  "Q-ONE-QUARTER" = "The measure barely registers a change confined to one quarter.",
  "Q-NOT-TRAVELLER" = "Measured variation across the year, not the difficulty any individual traveller faced.",
  "Q-FARE-SEAS-WINDOWS" = "Fare seasonality windows: 2010-12 and 2022-24.",
  "Q-SUPPLEMENTARY" = "Supplementary check, specified after the preregistered tests in a frozen addendum; it changes no preregistered outcome.",
  "Q-COUNTS-ONLY" = "Counts of routes and passenger coverage only; no route is named and no route-level or passenger-weighted fare change is shown.")

site_doc <- list(schema_version = "1.0.0", tier = "public", fare_mode = "cleared", decision_id = DECISION_ID,
  generated_by = "R/17_phase5_export_cleared.R", measure = quals[["Q-MEASURE"]],
  rounding = "C1 and C2 whole dollars; C4 levels one decimal percent; every change is computed from unrounded frozen values, then rounded to a whole percent; C6 coverage whole percent.",
  qualifications = quals, values = values)
list_doc <- list(decision_id = DECISION_ID, decision_table = DECISION_TABLE, decision_table_md5 = unname(tools::md5sum(DECISION_TABLE)), values = values)

write_json(site_doc, SITE_FILE, auto_unbox = TRUE, digits = NA, pretty = TRUE)
write_json(list_doc, CLEARED_LIST, auto_unbox = TRUE, digits = NA, pretty = TRUE)

# Manifest: switch to the cleared tier and archive the synthetic stand-ins
man_path <- "site/data/manifest.json"
man <- fromJSON(man_path, simplifyVector = FALSE)
if (file.exists("site/data/fares_synthetic.json")) {
  dir.create("design/phase4_archive", recursive = TRUE, showWarnings = FALSE)
  stopifnot(file.rename("site/data/fares_synthetic.json", "design/phase4_archive/fares_synthetic.json"))
}
man$files <- Filter(function(f) !(f$file %in% c("fares_synthetic.json", "fares_cleared.json")), man$files)
man$files <- c(man$files, list(list(file = "fares_cleared.json", md5 = unname(tools::md5sum(SITE_FILE)))))
man$fare_mode <- "cleared"
man$fare_disclosure <- list(decision_id = DECISION_ID, decision_record = "decisions/2026-12-13_phase5_disclosure.md",
  cleared_list = CLEARED_LIST, cleared_list_md5 = unname(tools::md5sum(CLEARED_LIST)), generated_by = "R/17_phase5_export_cleared.R")
write_json(man, man_path, auto_unbox = TRUE, pretty = TRUE)

cat("P5 cleared export (", DECISION_ID, "): C1 4 units, C2 ", length(c2), " quarters, C4 values IW/SJU, direction BQN/PSE, C6 counts IW/SJU.\n",
    "Now run: node tools/fares_cleared.mjs && node tools/check_public.mjs --source\n", sep = "")
