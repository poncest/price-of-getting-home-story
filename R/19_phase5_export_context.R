# =============================================================================
# PGH · Phase 5 (PGH_12) — public seat context for B1, M1 and the H3 US line
# (story spec addendum 2 §B3, approved 2026-12-14 with amendments §B9).
# Public BTS T-100 values only; pass-through from the closed DX extension outputs:
#   outputs/phase5/dx/dx3_windows.csv   B1 and the H3 US line (scopes pr_in, national)
#   outputs/phase5/dx/dx2b_months.csv   M1 (island-wide, 12 months, two windows)
#   outputs/phase5/dx/dx2b_summary.csv  group medians and the every-month flag
# No estimate is computed here (R8 broadest reading: pass-through only).
# Cross-check: the Puerto Rico window seats must equal access_windows.json (frozen T2a).
# Writes site/data/seats_context.json and adds it to site/data/manifest.json.
# Order: R/15 (rewrites the manifest), then R/17, then this script.
# Independent verifier: node tools/seats_context.mjs
#
# Usage (repo root, laptop):  Rscript R/19_phase5_export_context.R
# =============================================================================
suppressPackageStartupMessages({ library(readr); library(jsonlite) })
SITE_FILE <- "site/data/seats_context.json"
DX <- "outputs/phase5/dx/"
INPUTS <- paste0(DX, c("dx3_windows.csv", "dx2b_months.csv", "dx2b_summary.csv", "dx3_comparability_checks.csv"))
stopifnot(all(file.exists(INPUTS)))

w <- read_csv(INPUTS[1], show_col_types = FALSE)
chk <- read_csv(INPUTS[4], show_col_types = FALSE)
stopifnot(nrow(chk) == 5, isTRUE(all(as.logical(chk$pass))))   # DX3 comparability: all five checks pass
scope_row <- function(s, label) {
  r <- w[w$scope == s, ]; stopifnot(nrow(r) == 1, r$years_ok == 6)
  list(scope = s, label = label, seats_start = r$seats_start, seats_end = r$seats_end, seats_change = r$seats_change,
       amp_start = r$amp_start, amp_end = r$amp_end, amp_change = r$amp_change)
}
bench <- list(scope_row("pr_in", "Puerto Rico (from the US mainland)"), scope_row("national", "US domestic (50 states and DC)"))

acc <- fromJSON("site/data/access_windows.json", simplifyVector = FALSE)
iw <- Filter(function(u) u$unit == "ISLAND-WIDE", acc$units)[[1]]
stopifnot(bench[[1]]$seats_start == iw$seats$start, bench[[1]]$seats_end == iw$seats$end)

m <- read_csv(INPUTS[2], show_col_types = FALSE); m <- m[m$unit == "ISLAND-WIDE", ]
m <- m[order(m$month), ]; stopifnot(nrow(m) == 12, all(m$month == 1:12), all(m$years_start == 3), all(m$years_end == 3))
months <- lapply(seq_len(12), function(i) list(month = as.integer(m$month[i]), seats_start = m$seats_start[i], seats_end = m$seats_end[i],
                                              seats_change = m$seats_change[i], group = m$group[i]))
sm <- read_csv(INPUTS[3], show_col_types = FALSE); sm <- sm[sm$unit == "ISLAND-WIDE", ]; stopifnot(nrow(sm) == 1)
stopifnot(sum(m$group == "lean") == 3, sum(m$group == "peak") == 3)
# Airport months with fewer seats than in 2010-12 (selection only; DX2b descriptive, disclosed in H4)
ma <- read_csv(INPUTS[2], show_col_types = FALSE)
months_lost <- lapply(setNames(nm = c("SJU", "BQN", "PSE")), function(u) { x <- ma[ma$unit == u, ]; stopifnot(nrow(x) == 12); I(as.integer(sort(x$month[x$seats_change < 0]))) })

doc <- list(schema_version = "1.0.0", tier = "public", generated_by = "R/19_phase5_export_context.R",
  source = "BTS T-100 Domestic Segment, scheduled passenger service; values passed through from the closed DX extension (decisions/2026-12-13_phase5_dx_results.md)",
  supplementary = "Supplementary check, specified after the preregistered tests in a frozen addendum; it changes no preregistered outcome.",
  benchmark = list(windows = list(start = "2010-2012", end = "2023-2025"),
    statistic = "median of the window: annual scheduled seats; seasonal amplitude = busiest minus leanest month as a share of the average month",
    units = bench),
  months = list(unit = "ISLAND-WIDE", windows = list(start = "2010-2012", end = "2023-2025"),
    groups = "lean and peak = the three months with the lowest and highest 2010-12 share of the year",
    lean_median_change = sm$lean_median_change, peak_median_change = sm$peak_median_change,
    every_month_gained = isTRUE(sm$every_month_gained), months = months),
  airport_months_fewer_seats = months_lost)
write_json(doc, SITE_FILE, auto_unbox = TRUE, digits = NA, pretty = TRUE)

man_path <- "site/data/manifest.json"
man <- fromJSON(man_path, simplifyVector = FALSE)
man$files <- Filter(function(f) f$file != "seats_context.json", man$files)
man$files <- c(man$files, list(list(file = "seats_context.json", md5 = unname(tools::md5sum(SITE_FILE)))))
write_json(man, man_path, auto_unbox = TRUE, pretty = TRUE)
cat("P5 seat context written: ", SITE_FILE, " (B1 2 scopes, M1 12 months). Now run: node tools/seats_context.mjs && node tools/check_public.mjs --source\n", sep = "")
