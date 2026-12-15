# =============================================================================
# PGH · Phase 0B S5 completeness and integrity checks (functions)
# -----------------------------------------------------------------------------
# Implements decisions/2026-12-11_phase0b_preregistration.md:
#   D1-a (T-100 months, row counts), structure, D1-b as amended by AM1 (gap
#   listing + classification by carrier reporting activity), D1-c(i)
#   reproducibility, R1 comparison, D1-d benchmark ratio (descriptive),
#   D2 (in-scope exact duplicates and repeated key K), DB1B cache integrity,
#   DB1C (D3 Market-ID and one-month checks, recorded at caching), CPI quarters.
# Pure functions on data frames where possible, so they can be tested offline.
# No threshold here that is not in the approved record.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })

MAINLAND <- c(state.abb, "DC")
T100_KEY <- c("YEAR", "MONTH", "UNIQUE_CARRIER_ENTITY", "ORIGIN_AIRPORT_ID", "DEST_AIRPORT_ID",
              "CLASS", "AIRCRAFT_TYPE", "AIRCRAFT_CONFIG")                     # D2 key K
T100_MEASURES <- c("DEPARTURES_SCHEDULED", "DEPARTURES_PERFORMED", "PAYLOAD", "SEATS", "PASSENGERS",
                   "FREIGHT", "MAIL", "RAMP_TO_RAMP", "AIR_TIME")

chk <- function(id, decision, check, blocking, ok, detail = "") {
  tibble(id, decision, check, blocking,
         status = if (is.na(ok)) "INFO" else if (ok) "PASS" else "FAIL", detail = as.character(detail))
}
ym_index <- function(y, m) as.integer(y) * 12L + as.integer(m) - 1L
ym_label <- function(i) sprintf("%d-%02d", i %/% 12L, i %% 12L + 1L)

# ---- T-100 file scan (one pass per file; keeps only what the checks need) ------
read_t100_chr <- function(f) {
  d <- read_csv(f, col_types = cols(.default = col_character()), na = character(),
                show_col_types = FALSE, progress = FALSE)
  d <- d[, !grepl("^\\.\\.\\.[0-9]+$", names(d)), drop = FALSE]   # trailing-comma column
  list(data = d, problems = nrow(readr::problems(d)))
}
scan_t100_file <- function(f) {
  r <- read_t100_chr(f); d <- r$data
  file_year <- as.integer(sub("^T100_([0-9]{4}).*$", "\\1", path_file(f)))
  y <- suppressWarnings(as.integer(as.numeric(d$YEAR))); m <- suppressWarnings(as.integer(as.numeric(d$MONTH)))
  nonnum <- sum(is.na(y) | is.na(m) | is.na(suppressWarnings(as.numeric(d$PASSENGERS))) |
                  is.na(suppressWarnings(as.numeric(d$SEATS))))
  d$ym <- ym_index(y, m)
  inscope <- d[d$ORIGIN_STATE_ABR == "PR" | d$DEST_STATE_ABR == "PR", , drop = FALSE]
  list(file = f, file_year = file_year, rows = nrow(d), problems = r$problems, nonnumeric = nonnum,
       outside_year = sum(y != file_year, na.rm = TRUE),
       month_rows = count(d, ym, name = "rows") |> mutate(file = path_file(f)),
       presence = distinct(d, UNIQUE_CARRIER, UNIQUE_CARRIER_ENTITY, ym),
       inscope = inscope,
       national_fg = d |> filter(CLASS %in% c("F", "G")) |>
         group_by(ym) |> summarise(passengers = sum(as.numeric(PASSENGERS)), .groups = "drop"))
}

# ---- D1-a: months present, not partial, one file each ---------------------------
check_d1a <- function(month_rows, first_ym, last_ym, partial = 0.5) {
  exp <- seq(first_ym, last_ym)
  mr <- month_rows |> group_by(ym) |> summarise(rows = sum(rows), n_files = n_distinct(file), .groups = "drop")
  missing <- setdiff(exp, mr$ym); after <- mr$ym[mr$ym > last_ym]; multi <- mr$ym[mr$n_files > 1]
  med <- mr |> filter(ym %in% exp) |> mutate(year = ym %/% 12L) |> group_by(year) |>
    mutate(med = median(rows)) |> ungroup()
  part <- med |> filter(rows < partial * med)
  low <- med |> mutate(ratio = rows / med) |> slice_min(ratio, n = 1, with_ties = FALSE)
  bind_rows(
    chk("S5-T01", "D1-a", "Every month in the frozen boundary present", TRUE, !length(missing),
        if (length(missing)) paste(ym_label(missing), collapse = ", ") else glue("{length(exp)}/{length(exp)} months")),
    chk("S5-T02", "D1-a", "No month after the frozen boundary", TRUE, !length(after), paste(ym_label(after), collapse = ", ")),
    chk("S5-T03", "D1-a", "No month in more than one file", TRUE, !length(multi), paste(ym_label(multi), collapse = ", ")),
    chk("S5-T04", "D1-a", "No partial month (< 50% of the year's median row count)", TRUE, !nrow(part),
        if (nrow(part)) paste(ym_label(part$ym), collapse = ", ") else
          glue("lowest {ym_label(low$ym)} at {round(low$ratio, 2)} of its year's median")))
}

check_structure <- function(scans) {
  s <- tibble(file = path_file(sapply(scans, `[[`, "file")), problems = sapply(scans, `[[`, "problems"),
              nonnumeric = sapply(scans, `[[`, "nonnumeric"), outside_year = sapply(scans, `[[`, "outside_year"))
  bad <- s |> filter(problems > 0 | nonnumeric > 0 | outside_year > 0)
  chk("S5-T05", "D1 structure", "No malformed rows, non-numeric key fields or rows outside the file's year", TRUE,
      !nrow(bad), if (nrow(bad)) paste(glue("{bad$file}: {bad$problems}/{bad$nonnumeric}/{bad$outside_year}"), collapse = "; ")
      else glue("{nrow(s)} files clean"))
}

# ---- D2: exact duplicates and repeated key K (in-scope rows) ---------------------
check_d2 <- function(inscope) {
  cols <- setdiff(names(inscope), "ym")
  exact <- inscope |> count(across(all_of(cols)), name = "n") |> filter(n > 1)
  rep_k <- inscope |> count(across(all_of(T100_KEY)), name = "n") |> filter(n > 1)
  list(table = rep_k,
       checks = bind_rows(
         chk("S5-T06", "D2", "In-scope rows: zero exact duplicates (extract columns)", TRUE, !nrow(exact),
             glue("{nrow(inscope)} rows; {sum(exact$n) - nrow(exact)} duplicate rows")),
         chk("S5-T07", "D2", "In-scope rows: key K unique", TRUE, !nrow(rep_k),
             glue("{nrow(rep_k)} repeated keys{if (nrow(rep_k)) '; months need an all-fields re-download (D2 step 1)' else ''}"))))
}

# ---- D1-b as amended (AM1): list gaps, classify each gap month -------------------
service_months <- function(inscope) {
  inscope |>
    filter(CLASS == "F", suppressWarnings(as.numeric(SEATS)) > 0,
           (ORIGIN_STATE_ABR %in% MAINLAND & DEST_STATE_ABR == "PR") |
             (ORIGIN_STATE_ABR == "PR" & DEST_STATE_ABR %in% MAINLAND)) |>
    distinct(UNIQUE_CARRIER, UNIQUE_CARRIER_ENTITY, ORIGIN, DEST, ym)
}
list_gaps <- function(svc) {
  svc |> group_by(UNIQUE_CARRIER, UNIQUE_CARRIER_ENTITY, ORIGIN, DEST) |> arrange(ym, .by_group = TRUE) |>
    mutate(next_ym = lead(ym)) |> filter(!is.na(next_ym), next_ym - ym > 1) |>
    transmute(gap_start = ym + 1L, gap_end = next_ym - 1L, length = next_ym - ym - 1L) |> ungroup()
}
classify_gap_months <- function(gaps, svc, presence) {
  if (!nrow(gaps)) return(tibble(UNIQUE_CARRIER = character(), UNIQUE_CARRIER_ENTITY = character(),
                                 ORIGIN = character(), DEST = character(), ym = integer(), class = character()))
  gm <- gaps |> rowwise() |> mutate(ym = list(seq(gap_start, gap_end))) |> ungroup() |>
    select(UNIQUE_CARRIER, UNIQUE_CARRIER_ENTITY, ORIGIN, DEST, ym) |> unnest(ym)
  same_pair_other_ent <- svc |> distinct(UNIQUE_CARRIER, ORIGIN, DEST, ym) |> mutate(b = TRUE)
  ent_filed <- presence |> distinct(UNIQUE_CARRIER_ENTITY, ym) |> mutate(a = TRUE)
  car_filed <- presence |> distinct(UNIQUE_CARRIER, ym) |> mutate(c = TRUE)
  gm |> left_join(same_pair_other_ent, by = c("UNIQUE_CARRIER", "ORIGIN", "DEST", "ym")) |>
    left_join(ent_filed, by = c("UNIQUE_CARRIER_ENTITY", "ym")) |>
    left_join(car_filed, by = c("UNIQUE_CARRIER", "ym")) |>
    mutate(class = case_when(!is.na(b) ~ "B same route under another entity code",
                             !is.na(a) ~ "A entity filed T-100 for other routes",
                             !is.na(c) ~ "C carrier filed under another entity code",
                             TRUE      ~ "D carrier filed no T-100 rows")) |>
    select(-a, -b, -c)
}

# ---- Month comparison (D1-c, R1, targeted re-downloads) --------------------------
month_rows_chr <- function(d, ym_sel) {
  x <- d[d$ym %in% ym_sel, setdiff(names(d), "ym"), drop = FALSE]
  sort(do.call(paste, c(x, sep = "\u001f")))
}
compare_month <- function(orig_data, redl_data, ym_sel) {
  a <- month_rows_chr(orig_data, ym_sel); b <- month_rows_chr(redl_data, ym_sel)
  list(identical = identical(a, b), n_orig = length(a), n_redl = length(b),
       only_orig = length(setdiff(a, b)), only_redl = length(setdiff(b, a)))
}

check_d1b_amended <- function(classified, resolved_months = integer()) {
  d <- classified |> filter(startsWith(class, "D"))
  unresolved <- setdiff(unique(d$ym), resolved_months)
  cls <- classified |> count(class)
  bind_rows(
    chk("S5-T08", "D1-b (AM1)", "Gaps listed and classified by carrier reporting activity", FALSE, NA,
        paste(glue("{cls$class}: {cls$n}"), collapse = "; ")),
    chk("S5-T09", "D1-b (AM1)", "Class D gap months (carrier filed nothing) resolved by targeted re-download", TRUE,
        !length(unresolved),
        if (length(unresolved)) paste("re-download needed:", paste(ym_label(sort(unresolved)), collapse = ", "))
        else glue("{n_distinct(d$ym)} class D months; all resolved")))
}

# ---- D1-d: benchmark parser and ratio (descriptive) -------------------------------
parse_data_elements <- function(html_file) {
  t <- paste(readLines(html_file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  rows <- regmatches(t, gregexpr("(?s)<tr class=\"dataTDRight\"[^>]*>.*?</tr>", t, perl = TRUE))[[1]]
  cells <- lapply(rows, function(r) {
    td <- regmatches(r, gregexpr("(?s)<td[^>]*>.*?</td>", r, perl = TRUE))[[1]]
    trimws(gsub("<[^>]+>", "", td))
  })
  cells <- Filter(function(x) length(x) == 5 && grepl("^[0-9]{1,2}$", x[2]), cells)
  tibble(year = as.integer(sapply(cells, `[`, 1)), month = as.integer(sapply(cells, `[`, 2)),
         domestic = as.numeric(gsub(",", "", sapply(cells, `[`, 3)))) |>
    mutate(ym = ym_index(year, month))
}

# ---- Survey caches and CPI ---------------------------------------------------------
check_db1b_caches <- function(plan_periods, prov, read_fun = read_cache) {
  res <- lapply(plan_periods, function(per) {
    p <- prov[prov$source == "DB1B" & prov$period == per, , drop = FALSE]
    y <- as.integer(substr(per, 1, 4)); q <- as.integer(substr(per, 6, 6))
    if (nrow(p) != 1) return(tibble(period = per, issue = "no provenance row"))
    f <- p$local_file
    if (!file_exists(f)) return(tibble(period = per, issue = "cache missing"))
    if (prov_md5(f) != p$cache_md5) return(tibble(period = per, issue = "cache checksum mismatch"))
    if (p$processing_version != "0A-2") return(tibble(period = per, issue = "processing version"))
    d <- read_fun(f)
    miss <- setdiff(c("MktID", "Year", "Quarter", "Origin", "Dest", "OriginState", "DestState",
                      "Passengers", "BulkFare", "MktFare"), names(d))
    if (length(miss)) return(tibble(period = per, issue = paste("missing", paste(miss, collapse = "/"))))
    if (nrow(d) && !all(d$Year == y & d$Quarter == q)) return(tibble(period = per, issue = "period mismatch"))
    if (anyDuplicated(d$MktID)) return(tibble(period = per, issue = "duplicate MktID"))
    tibble(period = per, issue = NA_character_,
           fare_col = if ("fare_col" %in% names(p) && nzchar(p$fare_col)) p$fare_col else "0A: not recorded (passed 0A schema)")
  })
  r <- bind_rows(res); bad <- r |> filter(!is.na(issue))
  fc <- if ("fare_col" %in% names(r)) r |> filter(is.na(issue)) |> count(fare_col) else tibble(fare_col = character(), n = integer())
  bind_rows(
    chk("S5-S01", "Completeness/integrity", "DB1B: every planned quarter cached; checksum, version, schema, period and MktID uniqueness", TRUE,
        !nrow(bad), if (nrow(bad)) paste(glue("{bad$period}: {bad$issue}"), collapse = "; ") else glue("{nrow(r)}/{length(plan_periods)} quarters")),
    chk("S5-S02", "Completeness/integrity", "DB1B fare column by quarter (source name before renaming to MktFare)", FALSE, NA,
        paste(glue("{fc$fare_col}: {fc$n}"), collapse = "; ")))
}

check_db1c <- function(months, prov) {
  r <- lapply(months, function(m) {
    p <- prov[prov$source == "DB1C" & prov$period == m, , drop = FALSE]
    if (nrow(p) != 1) return(paste(m, "no cache provenance"))
    if (!file_exists(p$cache_file) || prov_md5(p$cache_file) != p$cache_md5) return(paste(m, "cache missing or changed"))
    if (!file_exists(p$raw_file) || prov_md5(p$raw_file) != p$raw_md5) return(paste(m, "raw zip missing or changed"))
    if (p$reporting_months != m) return(paste(m, "reporting months", p$reporting_months))
    if (p$mktid_duplicates != "0") return(paste(m, "duplicate MktID"))
    if (p$mktid_prefix_mismatches != "0") return(paste(m, "MktID prefix mismatch"))
    NA_character_
  })
  bad <- Filter(Negate(is.na), r)
  chk("S5-S03", "D3 / integrity", "DB1C: one file per month; one reporting month; MktID unique; MktID prefix = RpYear/RpMonth; raw and cache unchanged",
      TRUE, !length(bad), if (length(bad)) paste(unlist(bad), collapse = "; ") else glue("{length(months)}/{length(months)} months"))
}

check_cpi <- function(cpi_file, first_q, last_q, base_year = 2024) {
  pr <- process_cpi(read_bls_cpi(cpi_file), as.Date("2010-01-01"), base_year)
  q <- pr$q |> mutate(key = Year * 4L + Quarter - 1L)
  need <- seq(first_q, last_q)
  incomplete <- setdiff(need, q$key[!is.na(q$cpi_q)])
  imputed <- pr$monthly |> filter(imputed) |> pull(date) |> format("%Y-%m")
  chk("S5-S04", "Completeness (G6)", "CPI: every fare quarter has three monthly values", TRUE, !length(incomplete),
      glue("{length(need) - length(incomplete)}/{length(need)} quarters complete; imputed months: {paste(imputed, collapse = ', ')}"))
}
