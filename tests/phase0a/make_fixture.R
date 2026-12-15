# =============================================================================
# PGH · Phase 0A synthetic fixture
# Builds a small, fully synthetic data/raw/ tree that mimics the BTS and BLS
# file layouts. No real data. Used only by run_failure_tests.R.
#
# Baseline facts the tests rely on:
#   - Qualifying airports: SJU, BQN, PSE (mainland class F service).
#   - MEM->SJU is class G (all-cargo, FedEx-like) and MCO->BQN has class L charters.
#   - STT->SJU (USVI) and SJU->SIG (intra-PR) are out of scope.
#   - PSE has no flights in Oct–Nov 2019 although those months are complete.
#   - T-100 latest year runs through T100_EXPECTED_LATEST (read from the script).
#   - CPI (BLS flat-file format) is missing Oct 2025 (shutdown) and runs through Oct 2026.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tidyr); library(fs) })

# Follow the script's predeclared latest T-100 month so fixture and config can't drift.
.latest <- sub('.*"(\\d{4}-\\d{2})".*', "\\1",
               grep("^T100_EXPECTED_LATEST <-", readLines("R/00_phase0a_spike.R"), value = TRUE))
T100_LATEST_Y <- as.integer(substr(.latest, 1, 4))
T100_LATEST_M <- as.integer(substr(.latest, 6, 7))

PR_APTS <- c("SJU", "BQN", "PSE", "SIG", "MAZ")
state_of <- function(a) case_when(
  a %in% PR_APTS ~ "PR", a == "STT" ~ "VI", a == "JFK" ~ "NY", a == "EWR" ~ "NJ",
  a == "BOS" ~ "MA", a == "LAX" ~ "CA", a == "MEM" ~ "TN", TRUE ~ "FL")

zip_csv <- function(df, csv_name, zip_path) {
  tmp <- path(tempdir(), csv_name)
  write_csv(df, tmp)
  zip(zip_path, tmp, flags = "-jq")
  file_delete(tmp)
}

make_db1b <- function(y, q, seed) {
  set.seed(seed)
  n <- 3000
  d <- tibble(MktID = sprintf("%d%d%06d", y, q, seq_len(n)), Year = y, Quarter = q,
              Origin = sample(c("JFK", "MCO", "EWR", "BOS", "LAX", "STT"), n, TRUE,
                              prob = c(.3, .3, .15, .1, .1, .05)),
              Dest = sample(c("SJU", "BQN", "PSE", "SIG", "LAX"), n, TRUE,
                            prob = c(.6, .15, .08, .02, .15))) |>
    filter(Origin != Dest)
  flip <- sample(nrow(d), 400)
  tmp <- d$Origin[flip]; d$Origin[flip] <- d$Dest[flip]; d$Dest[flip] <- tmp
  d |> mutate(OriginState = state_of(Origin), DestState = state_of(Dest),
              OriginAirportID = 1L, DestAirportID = 2L,
              Passengers = sample(1:3, n(), TRUE),
              MktFare = round(rlnorm(n(), log(250 + 10 * (y - 2010)), .5)),
              BulkFare = rbinom(n(), 1, .02), MktCoupons = 1L,
              MktMilesFlown = 1600, NonStopMiles = 1600) |>
    mutate(MktFare = if_else(row_number() <= 20, 0, MktFare))
}

# Mirrors the real Jul–Sep 2025 files: real column names (MktID, SchFlYear,
# SchFlMonth, V_Yield), V_Yield "0" on ~99% of rows and blank on $0 fares.
# doc_names = TRUE writes the BTS record-description spellings instead.
make_db1c <- function(m, seed, doc_names = FALSE) {
  set.seed(seed)
  n <- 8000
  d <- tibble(MktID = sprintf("2025%02d%07d", m, seq_len(n)), RpYear = 2025L,
         RpQuarter = as.integer((m - 1) %/% 3 + 1), RpMonth = as.integer(m),
         SchFlYear = 2025L, SchFlQuarter = as.integer(pmin(4, (m - 1) %/% 3 + 1 + rbinom(n, 1, .2))),
         SchFlMonth = as.integer(m),
         Origin = sample(c("JFK", "MCO", "EWR"), n, TRUE),
         Dest = sample(c("SJU", "BQN", "PSE"), n, TRUE, prob = c(.75, .18, .07))) |>
    mutate(OriginState = state_of(Origin), DestState = "PR", OriginAirportID = 1L,
           DestAirportID = 2L, Passengers = 1, MktAmount = round(rlnorm(n, log(330), .5), 2),
           MktCoupons = 1L, NonStopMiles = 1600, MilesTraveled = 1600,
           PurchaseWindowGroup = "21AP", Break_LegacyLogic = sample(c("1", ""), n, TRUE),
           MktGeoType = 1L, ItinGeoType = 1L, RpCarrier = "B6", IssuingCarrier = "B6")
  zero <- sample(n, round(n * .01))
  d$MktAmount[zero] <- 0
  d$V_Yield <- ifelse(seq_len(n) %in% zero, "", "0")
  if (doc_names) d <- rename(d, MKTID = MktID, SchFlYr = SchFlYear, SchFlMo = SchFlMonth, VYield = V_Yield)
  d
}

make_t100 <- function(y) {
  months <- if (y == T100_LATEST_Y) seq_len(T100_LATEST_M) else 1:12
  routes <- c("JFK-SJU", "MCO-SJU", "EWR-BQN", "MCO-PSE", "SJU-JFK", "STT-SJU", "SJU-SIG", "BOS-LAX")
  bind_rows(expand_grid(MONTH = months, route = routes, CLASS = "F"),
            tibble(MONTH = months, route = "MEM-SJU", CLASS = "G"),
            tibble(MONTH = months, route = "MCO-BQN", CLASS = "L")) |>
    separate(route, c("ORIGIN", "DEST")) |>
    filter(!(DEST == "PSE" & y == 2019 & MONTH %in% 10:11)) |>     # genuine zero service
    mutate(YEAR = y, ORIGIN_STATE_ABR = state_of(ORIGIN), DEST_STATE_ABR = state_of(DEST),
           UNIQUE_CARRIER = if_else(CLASS == "G", "FX", "B6"),
           DEPARTURES_SCHEDULED = 60, DEPARTURES_PERFORMED = 58,
           SEATS = if_else(CLASS == "G", 0, 58 * 180),
           PASSENGERS = if_else(CLASS == "G", 0, round(58 * 180 * .85)),
           AIRCRAFT_TYPE = 694, DISTANCE = 1600) |>
    rename_with(tolower)            # BTS exports are often lower-case
}

make_cpi <- function(end = as.Date("2026-10-01")) {
  # BLS flat-file layout (cu.data.1.AllItems): padded, tab-separated; M13 = annual
  # average (ignored by the reader); Oct 2025 absent (not collected, shutdown);
  # a decoy series that must be filtered out.
  dates <- seq(as.Date("2009-01-01"), end, by = "month")
  m <- tibble(series_id = "CUUR0000SA0   ",
              year = format(dates, "%Y"),
              period = sprintf("M%s", format(dates, "%m")),
              value = sprintf("%12.3f", round(215 * 1.0022^seq_along(dates), 3)),
              footnote_codes = "") |>
    filter(!(year == "2025" & period == "M10"))
  annual <- m |> group_by(series_id, year) |>
    summarise(value = sprintf("%12.3f", mean(as.numeric(value))), .groups = "drop") |>
    mutate(period = "M13", footnote_codes = "")
  decoy <- mutate(m, series_id = "CUSR0000SA0   ", value = sprintf("%12.3f", 999))
  bind_rows(m, annual, decoy) |> select(series_id, year, period, value, footnote_codes)
}

# Build a baseline fixture in `root`. `mutate_fn(root)` applies a scenario change.
make_fixture <- function(root, db1b_edit = NULL, db1c_months = 7:9, cpi_end = as.Date("2026-10-01"),
                         t100_edit = NULL, db1c_doc_names = FALSE) {
  dir_create(path(root, "data/raw", c("db1b", "db1c", "t100", "cpi")))
  spike <- list(c(2010, 1), c(2019, 4), c(2024, 2), c(2024, 3), c(2025, 2))
  for (i in seq_along(spike)) {
    y <- spike[[i]][1]; q <- spike[[i]][2]
    d <- make_db1b(y, q, seed = i)
    if (!is.null(db1b_edit)) d <- db1b_edit(d, y, q)
    zip_csv(d, sprintf("Origin_and_Destination_Survey_DB1BMarket_%d_%d.csv", y, q),
            path(root, "data/raw/db1b", sprintf("DB1BMarket_%d_Q%d.zip", y, q)))
  }
  for (m in db1c_months) {
    zip_csv(make_db1c(m, seed = 100 + m, doc_names = db1c_doc_names), sprintf("DB1C_Market_2025_%02d.csv", m),
            path(root, "data/raw/db1c", sprintf("DB1C_2025_%02d.zip", m)))
  }
  for (y in c(2010, 2019, 2024, 2025, 2026)) {
    d <- make_t100(y)
    if (!is.null(t100_edit)) d <- t100_edit(d, y)
    write_csv(d, path(root, "data/raw/t100", sprintf("T_T100D_SEGMENT_ALL_CARRIER_%d.csv", y)))
  }
  write_tsv(make_cpi(cpi_end), path(root, "data/raw/cpi", sprintf("CUUR0000SA0_%s.txt", Sys.Date())))
  # The spike sources its helpers relative to the project root.
  dir_create(path(root, "R/functions"))
  file_copy("R/functions/cpi.R", path(root, "R/functions/cpi.R"), overwrite = TRUE)
  invisible(root)
}
