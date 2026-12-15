# =============================================================================
# PGH · Phase 5 diagnostic extension DX — runner (owner-run on the laptop)
# -----------------------------------------------------------------------------
# Pre-specification: decisions/2026-12-13_phase5_diagnostic_addendum_DX.md (FROZEN).
# Refuses to run unless that file is committed unchanged and matches the SHA-256
# recorded below (no post-hoc edits to the pre-specification).
# Reads frozen Phase 1 datasets (via the Phase 2 guarded reader, which refuses
# *_restricted files), frozen Stage B B1 outputs, and (DX3) raw T-100 files.
# Writes only to outputs/phase5/dx/ (gitignored). Changes no frozen artifact and
# no H0-H4 outcome. Order (§5): dx1, dx2b, dx2c, dx2a, then dx3 if within the cap.
#
# Usage (repo root):
#   Rscript R/18_phase5_dx.R            # dx1 + dx2 (tier 1 core)
#   Rscript R/18_phase5_dx.R dx3        # benchmark (only if the cap allows; §4)
#   Rscript R/18_phase5_dx.R all
# Tests first:  Rscript tests/phase5/dx/run_dx_tests.R
# =============================================================================
suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })
ROOT <- normalizePath(".")
sys.source(path(ROOT, "R/functions/p2_tests.R"), envir = globalenv())
sys.source(path(ROOT, "R/functions/wquantile.R"), envir = globalenv())
sys.source(path(ROOT, "R/functions/p5_dx.R"), envir = globalenv())

P5_DX_ADDENDUM_SHA256 <- "2fca36ec664335a40e12d88785b2e33ef164cc7b961c81e01f3b9dfb3d5ba938"
args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "core"
if (!mode %in% c("core", "dx3", "all")) stop("mode must be core, dx3 or all")
OUT <- path(ROOT, "outputs/phase5/dx"); dir_create(OUT)
SB <- path(ROOT, "outputs/phase2/stage_b/B1")

# ---------------------------------------------------------------- frozen pre-specification guard
sha256 <- tryCatch(system2("shasum", c("-a", "256", shQuote(path(ROOT, P5_DX_ADDENDUM))), stdout = TRUE), error = function(e) NA_character_)
sha256 <- sub("\\s.*$", "", sha256[1])
tracked <- length(system2("git", c("ls-files", "--error-unmatch", shQuote(P5_DX_ADDENDUM)), stdout = TRUE, stderr = FALSE)) > 0
clean <- tracked && identical(system2("git", c("status", "--porcelain", "--", shQuote(P5_DX_ADDENDUM)), stdout = TRUE), character(0))
if (!identical(sha256, P5_DX_ADDENDUM_SHA256)) stop("DX pre-specification changed or unreadable: SHA-256 ", sha256, " != frozen ", P5_DX_ADDENDUM_SHA256)
if (!clean) stop("Commit the frozen DX addendum before running (", P5_DX_ADDENDUM, " is untracked or modified).")
commit <- system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE)

w <- function(df, name) { p2_assert_r8(df, name); write_csv(df, path(OUT, name)); invisible(df) }
cls <- list()
info <- tibble(run_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), commit = commit, mode = mode, addendum_sha256 = sha256)

if (mode %in% c("core", "all")) {
  d <- p2_load(ROOT)
  mf <- d$p1_market_fares; fc <- d$p1_fare_cells; fl_links <- d$p1_fixed_basket_links
  cs <- d$p1_capacity_seasonality; fs <- d$p1_fare_seasonality; fa <- d$p1_fare_annual
  e1 <- read_csv(path(SB, "p2x_e1_market_fares.csv"), show_col_types = FALSE)
  fb <- read_csv(path(SB, "p2b_fixed_basket.csv"), show_col_types = FALSE)
  l6 <- read_csv(path(SB, "p2b_sens_l6_l7.csv"), show_col_types = FALSE)

  # ---------------------------------------------------------------- DX1
  dx1_rows <- list(); cov_rows <- list(); mkts <- list(); t1c_rows <- list(); dx1_cls <- list()
  for (u in c(P2_ISLAND, "SJU", "BQN", "PSE")) {
    mw <- p5_market_windows(mf, u); mkts[[u]] <- mw
    thin <- paste(e1$origin, e1$dest)[e1$thin %in% TRUE]
    el_p <- p5_eligible(mw, "primary"); el_s <- p5_eligible(mw, "strict"); el_l <- p5_eligible(mw, "loose")
    el_v3 <- el_l & !(paste(mw$origin, mw$dest) %in% thin)
    tab <- bind_rows(
      mutate(p5_dx1_summary(mw, el_p, "start"), id = "DX1-P", rule = "primary eligibility, start-window weights"),
      mutate(p5_dx1_summary(mw, el_p, "end"),   id = "V1", rule = "primary eligibility, end-window weights"),
      mutate(p5_dx1_summary(mw, el_p, "none"),  id = "V2", rule = "primary eligibility, unweighted median"),
      mutate(p5_dx1_summary(mw, el_v3, "start"), id = "V3", rule = "E1 rule excluding E1 thin markets, start weights"),
      mutate(p5_dx1_summary(mw, el_s, "start"), id = "V4", rule = "strict eligibility (>= 9 of 12), start weights"),
      mutate(p5_dx1_summary(mw, el_l, "start"), id = "V5", rule = "E1 rule (>= 1 quarter per window), start weights")) |>
      mutate(unit = u, .before = 1)
    dx1_rows[[u]] <- tab
    cv <- p5_dx1_coverage(mw, el_p, fc, mf, u); cov_rows[[u]] <- cv
    if (u %in% c(P2_ISLAND, "SJU")) {
      p <- tab$change[tab$id == "DX1-P"]; v <- setNames(tab$change[tab$id != "DX1-P"], tab$id[tab$id != "DX1-P"])
      dx1_cls[[u]] <- tibble(item = "DX1", unit = u, bears_on = "F1 (route-mix caveat)",
        classification = p5_dx1_classify(p, v, cv$coverage_primary[cv$side == "start"], cv$coverage_primary[cv$side == "end"], tab$markets[tab$id == "DX1-P"]))
    }
    for (f in c("all", "no_pandemic", "window_years")) t1c_rows[[paste(u, f)]] <- p5_t1c_variant(fl_links, u, f)
  }
  dx1 <- bind_rows(dx1_rows); cov <- bind_rows(cov_rows); t1c <- bind_rows(t1c_rows)
  # reproduction checks (I-DX-3, I-DX-4)
  e1chk <- p5_e1_check(mkts[[P2_ISLAND]], e1)
  fz <- fb[fb$unit == P2_ISLAND & fb$comparison == "C3", ]
  t1chk <- t1c[t1c$unit == P2_ISLAND & t1c$variant == "all", ]
  repro <- bind_rows(
    tibble(check = "E1 reproduced (loose rule, unweighted direction counts)", pass = e1chk$reproduced, detail = glue("DX {e1chk$dx_lower}/{e1chk$dx_markets} lower; E1 {e1chk$e1_lower}/{e1chk$e1_markets}")),
    tibble(check = "Frozen T1c C3 island-wide reproduced", pass = t1chk$links == fz$t1c_links && t1chk$links_up == fz$t1c_positive && t1chk$links_down == fz$t1c_negative,
           detail = glue("DX {t1chk$links_up} up / {t1chk$links_down} down of {t1chk$links}; frozen {fz$t1c_positive} / {fz$t1c_negative} of {fz$t1c_links}")))
  # BQN, PSE: counts only (§2); drop their fare summaries from the written table
  dx1_out <- dx1 |> mutate(change = ifelse(unit %in% c("BQN", "PSE"), NA_real_, change), band = ifelse(unit %in% c("BQN", "PSE"), NA_character_, band))
  w(dx1_out, "dx1_market_cohort.csv"); w(cov, "dx1_coverage.csv"); w(t1c, "dx1_t1c_variants.csv"); w(repro, "dx1_reproduction_checks.csv")
  # H-b (pandemic) read as consistent / not consistent only
  base <- t1c[t1c$unit == P2_ISLAND & t1c$variant == "all", ]; v6 <- t1c[t1c$unit == P2_ISLAND & t1c$variant == "no_pandemic", ]
  hyp <- tibble(hypothesis = "H-b pandemic links", test = "V6 vs frozen T1c (island-wide)",
                reading = if (is.na(v6$median_link_change) || is.na(base$median_link_change)) "insufficient"
                          else if (v6$median_link_change < base$median_link_change) "consistent with H-b (median moves down without 2020-21 links)"
                          else "not consistent with H-b")
  w(hyp, "dx1_hypothesis_hb.csv")
  cls <- c(cls, dx1_cls)

  # ---------------------------------------------------------------- DX2b, DX2c
  b <- lapply(c(P2_ISLAND, "SJU", "BQN", "PSE"), function(u) p5_dx2b(cs, u))
  w(bind_rows(lapply(b, `[[`, "months")), "dx2b_months.csv"); b_sum <- bind_rows(lapply(b, `[[`, "summary")); w(b_sum, "dx2b_summary.csv")
  for (u in c(P2_ISLAND, "SJU")) cls[[paste0("dx2b", u)]] <- tibble(item = "DX2b", unit = u, bears_on = "F3 / H0 timing gloss",
    classification = if (b_sum$every_month_gained[b_sum$unit == u]) "qualifies (every month gained seats)" else "confirms (some months lost seats)")
  cq <- lapply(c(P2_ISLAND, "SJU"), function(u) p5_dx2c(fc, fs, u))
  w(bind_rows(lapply(cq, `[[`, "quarters")), "dx2c_quarters_INTERNAL.csv"); c_sum <- bind_rows(lapply(cq, `[[`, "summary")); w(c_sum, "dx2c_summary.csv")
  for (u in c(P2_ISLAND, "SJU")) cls[[paste0("dx2c", u)]] <- tibble(item = "DX2c", unit = u, bears_on = "F3 / H0 timing gloss",
    classification = if (c_sum$all_quarters_lower[c_sum$unit == u]) "qualifies (every season cheaper)" else "confirms (not every season cheaper)")

  # ---------------------------------------------------------------- DX2a
  sgn <- function(u, meas) l6$slope_sign[l6$hypothesis == "H3" & l6$unit == u & l6$measure == meas & grepl("^primary", l6$variant)]
  cap_annual <- p2_cap_amplitude(cs); mrsd_annual <- p2_fare_mrsd(fs, fc, fa)
  a <- c(lapply(c(P2_ISLAND, "SJU", "BQN", "PSE"), function(u) p5_dx2a(cap_annual, u, "amplitude", 2010:2012, 2023:2025, 2L, 2022:2025, 3L, sgn(u, "T3a capacity relative amplitude"), "capacity RA_cap")),
         lapply(c(P2_ISLAND, "SJU"), function(u) p5_dx2a(mrsd_annual, u, "mrsd", 2010:2012, 2022:2024, 2L, 2022:2024, 2L, sgn(u, "T3b fare MRSD"), "fare MRSD")))
  a_sum <- bind_rows(lapply(a, `[[`, "summary"))
  w(a_sum, "dx2a_persistence.csv"); w(bind_rows(lapply(a, `[[`, "loo")), "dx2a_leave_one_out.csv"); w(bind_rows(lapply(a, `[[`, "annual")), "dx2a_annual_INTERNAL.csv")
  for (i in seq_len(nrow(a_sum))) if (a_sum$unit[i] %in% c(P2_ISLAND, "SJU"))
    cls[[paste0("dx2a", i)]] <- tibble(item = paste("DX2a", a_sum$measure[i]), unit = a_sum$unit[i], bears_on = "F3",
      classification = if (a_sum$classification[i] == "persistent") "confirms (persistent)" else "qualifies (unstable)")
}

if (mode %in% c("dx3", "all")) {
  files <- path(ROOT, "data/raw/t100", paste0("T100_", 2010:2025, ".csv"))
  miss <- files[!file_exists(files)]
  if (length(miss)) {
    cls[["dx3"]] <- tibble(item = "DX3", unit = "PR vs US domestic", bears_on = "context", classification = "insufficient (raw T-100 files missing)")
  } else {
    mon <- p5_t100_monthly(files); cmp <- p5_dx3_compare(mon)
    acc <- jsonlite::fromJSON(path(ROOT, "site/data/access_windows.json"), simplifyVector = FALSE)$units
    iw <- Filter(function(x) x$unit == P2_ISLAND, acc)[[1]]
    k <- p5_dx3_classify(cmp$windows, c(start = iw$seats$start, end = iw$seats$end))
    w(cmp$windows, "dx3_windows.csv"); w(cmp$annual, "dx3_annual.csv"); w(k$checks, "dx3_comparability_checks.csv")
    cls[["dx3"]] <- tibble(item = "DX3", unit = "PR vs US domestic", bears_on = "context",
                           classification = if (k$classification == "comparable") paste(k$seats_wording, k$amp_wording) else "insufficient (comparability not established; deferred)")
  }
}

out <- bind_rows(cls); w(out, paste0("dx_classification_", mode, ".csv")); w(info, paste0("dx_run_info_", mode, ".csv"))
cat("DX run (", mode, ") at ", commit, ": ", nrow(out), " classified items -> ", OUT, "\n", sep = "")
print(out, n = Inf, width = 200)
