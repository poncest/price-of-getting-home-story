# =============================================================================
# PGH · Phase 0B S5 — completeness and integrity checks
# -----------------------------------------------------------------------------
#   Rscript R/04_phase0b_s5_checks.R
#
# Read-only over registered data. Applies the approved pre-registration
# (decisions/2026-12-11_phase0b_preregistration.md), D1 as amended by AM1 (§10).
# Writes outputs/phase0b/s5_*.csv and outputs/phase0b/s5_report.md.
# Exit status 1 if any blocking check fails. Changes no data and no criterion.
# =============================================================================

source("R/functions/provenance.R")
source("R/functions/cpi.R")
source("R/functions/acquire_0b.R")
source("R/functions/s5_checks.R")
source("R/config_phase0b.R")
OUT <- "outputs/phase0b"; dir_create(OUT)
t0 <- Sys.time()
checks <- list(); add <- function(x) checks[[length(checks) + 1]] <<- x

reg <- read_register()
superseded <- reg$supersedes[reg$supersedes != ""]
active <- reg[!reg$register_id %in% superseded, , drop = FALSE]

# ---- Custody: every active registered file (except deleted DB1B zips) unchanged -----
cust <- active |> filter(source != "DB1B") |> rowwise() |>
  mutate(ok = file_exists(local_file) && prov_md5(local_file) == md5) |> ungroup()
add(chk("S5-C01", "Provenance", "Every active registered file present and unchanged (DB1B zips deleted by design; checked via caches)",
        TRUE, all(cust$ok), if (all(cust$ok)) glue("{nrow(cust)} files") else paste(cust$local_file[!cust$ok], collapse = "; ")))

# ---- T-100 scan ------------------------------------------------------------------
first_ym <- ym_index(substr(T100_FIRST_MONTH, 1, 4), substr(T100_FIRST_MONTH, 6, 7))
last_ym  <- ym_index(substr(T100_EXPECTED_LATEST, 1, 4), substr(T100_EXPECTED_LATEST, 6, 7))
t100_files <- dir_ls("data/raw/t100", regexp = "/T100_[0-9]{4}\\.csv$", recurse = FALSE)
message("Scanning ", length(t100_files), " T-100 files ...")
scans <- lapply(t100_files, scan_t100_file)
month_rows <- bind_rows(lapply(scans, `[[`, "month_rows"))
inscope    <- bind_rows(lapply(scans, `[[`, "inscope"))
presence   <- bind_rows(lapply(scans, `[[`, "presence")) |> distinct()
nat_fg     <- bind_rows(lapply(scans, `[[`, "national_fg")) |> group_by(ym) |> summarise(passengers = sum(passengers), .groups = "drop")
add(check_d1a(month_rows, first_ym, last_ym))
add(check_structure(scans))
write_csv(month_rows |> mutate(month = ym_label(ym)) |> select(month, rows, file), path(OUT, "s5_t100_month_rows.csv"))

d2 <- check_d2(inscope); add(d2$checks)
write_csv(d2$table, path(OUT, "s5_t100_key_repeats.csv"))

# Original data for one month, read from its yearly file.
orig_month <- function(ym_sel) {
  d <- read_t100_chr(path("data/raw/t100", glue("T100_{ym_sel %/% 12L}.csv")))$data
  d$ym <- ym_index(as.numeric(d$YEAR), as.numeric(d$MONTH)); d
}
redl_data <- function(f) { d <- read_t100_chr(f)$data; d$ym <- ym_index(as.numeric(d$YEAR), as.numeric(d$MONTH)); d }

# ---- D1-c(i): pre-registered reproducibility months (C7) ---------------------------
repro <- lapply(c("2018_06", "2019_05", "2021_11"), function(k) {
  f <- path("data/raw/t100_validation", glue("T100_{k}_redownload.csv"))
  ymk <- ym_index(substr(k, 1, 4), substr(k, 6, 7))
  if (!verify_registered(f)$ok) return(tibble(month = ym_label(ymk), identical = FALSE, detail = "not registered/changed"))
  cm <- compare_month(orig_month(ymk), redl_data(f), ymk)
  tibble(month = ym_label(ymk), identical = cm$identical,
         detail = glue("{cm$n_orig}/{cm$n_redl} rows; only original {cm$only_orig}; only re-download {cm$only_redl}"))
})
repro <- bind_rows(repro)
add(chk("S5-T10", "D1-c(i)", "Pre-registered reproducibility months identical row for row (national)", TRUE,
        all(repro$identical), paste(glue("{repro$month}: {repro$detail}"), collapse = "; ")))

# ---- R1: 2025-2026 replacements vs archived originals ------------------------------
r1 <- lapply(c("2025", "2026"), function(y) {
  f <- path("data/raw/t100", glue("T100_{y}.csv")); arch <- path("data/raw/t100/_0a_archive", glue("T100_{y}.csv"))
  new <- active_row(reg, f)
  if (!nrow(new) || new$supersedes == "") return(tibble(year = y, ok = FALSE, detail = "no replacement row"))
  old <- reg[reg$register_id == new$supersedes, ]
  if (!file_exists(arch) || prov_md5(arch) != old$md5) return(tibble(year = y, ok = FALSE, detail = "archived original missing/changed"))
  if (new$md5 == old$md5) return(tibble(year = y, ok = TRUE, detail = "byte-identical"))
  a <- redl_data(arch); b <- redl_data(f)
  diff <- Filter(function(m) !compare_month(a, b, m)$identical, sort(unique(c(a$ym, b$ym))))
  tibble(year = y, ok = !length(diff), detail = if (length(diff)) paste("months differ:", paste(ym_label(diff), collapse = ", ")) else "all months identical")
})
r1 <- bind_rows(r1)
add(chk("S5-T11", "R1 / D1-c(iii)", "2025-2026 replacements match their originals month by month (differences need evidence under D1-c(iii)/C3)",
        TRUE, all(r1$ok), paste(glue("{r1$year}: {r1$detail}"), collapse = "; ")))

# ---- D1-b as amended (AM1) ----------------------------------------------------------
svc  <- service_months(inscope)
gaps <- list_gaps(svc)
gm   <- classify_gap_months(gaps, svc, presence)
d_months <- unique(gm$ym[startsWith(gm$class, "D")])
resolved <- Filter(function(m) {                      # targeted re-downloads of class D months
  cand <- c(path("data/raw/t100_validation", sprintf("T100_%d_%02d_redownload.csv", m %/% 12L, m %% 12L + 1L)),
            path("data/raw/t100_validation", sprintf("T100_%d_redownload.csv", m %/% 12L)))
  cand <- cand[file_exists(cand)]
  length(cand) && verify_registered(cand[1])$ok && compare_month(orig_month(m), redl_data(cand[1]), m)$identical
}, d_months)
add(check_d1b_amended(gm, unlist(resolved)))
write_csv(gaps |> mutate(gap_start = ym_label(gap_start), gap_end = ym_label(gap_end)), path(OUT, "s5_t100_gaps.csv"))
write_csv(gm |> mutate(month = ym_label(ym)) |> select(-ym), path(OUT, "s5_t100_gap_months_classified.csv"))

# ---- D1-d: benchmark ratio (descriptive, non-blocking) ---------------------------------
bf <- active$local_file[active$source == "BENCHMARK"]
if (length(bf)) {
  bm <- parse_data_elements(bf[length(bf)])
  ratio <- bm |> inner_join(nat_fg, by = "ym") |> filter(ym >= first_ym, ym <= last_ym) |>
    mutate(month = ym_label(ym), ratio = passengers / domestic) |> select(month, our_fg_domestic = passengers, benchmark_domestic = domestic, ratio)
  write_csv(ratio, path(OUT, "s5_benchmark_ratio.csv"))
  add(chk("S5-T12", "D1-d", "BTS Data Elements ratio (descriptive; definition not comparable, never pass/fail)", FALSE, NA,
          glue("{nrow(ratio)} months compared; ratio range {round(min(ratio$ratio), 4)}–{round(max(ratio$ratio), 4)}; exact matches {sum(ratio$our_fg_domestic == ratio$benchmark_domestic)}")))
} else add(chk("S5-T12", "D1-d", "BTS Data Elements ratio", FALSE, NA, "benchmark file not registered"))

# ---- Survey caches and CPI --------------------------------------------------------------
plan <- read_csv("decisions/evidence/2026-12-11_phase0b_acquisition_plan.csv", col_types = cols(.default = "c"), show_col_types = FALSE)
message("Checking 62 DB1B caches ...")
add(check_db1b_caches(plan$period[plan$source == "DB1B"], read_prov(DB1B_PROV_FILE)))
db1c_months <- format(seq(as.Date(paste0(DB1C_FIRST_MONTH, "-01")), as.Date(paste0(DB1C_EXPECTED_LATEST, "-01")), by = "month"), "%Y%m")
add(check_db1c(db1c_months, read_prov(DB1C_PROV_FILE)))
cpi_reg <- active[active$source == "CPI", ]
if (nrow(cpi_reg)) {
  add(check_cpi(cpi_reg$local_file[nrow(cpi_reg)], first_q = 2010L * 4L, last_q = 2026L * 4L + 1L))   # 2010Q1–2026Q2
} else add(chk("S5-S04", "Completeness (G6)", "CPI registered", TRUE, FALSE, "no registered CPI file"))

# ---- Report ------------------------------------------------------------------------------
res <- bind_rows(checks)
write_csv(res, path(OUT, "s5_checks.csv"))
blocking_fail <- res |> filter(blocking, status == "FAIL")
verdict <- if (nrow(blocking_fail)) "FAIL — blocking checks not passed" else "PASS — all blocking checks passed"
md <- c("# PGH · Phase 0B S5 completeness and integrity", "",
        glue("Generated {format(Sys.time(), '%Y-%m-%d %H:%M %Z')} by R/04_phase0b_s5_checks.R ({round(as.numeric(difftime(Sys.time(), t0, units = 'mins')), 1)} min)."),
        "Criteria: `decisions/2026-12-11_phase0b_preregistration.md` (D1 as amended by AM1).", "",
        glue("## Verdict: {verdict}"), "",
        "| ID | Decision | Check | Blocking | Status | Detail |", "|---|---|---|---|---|---|",
        glue("| {res$id} | {res$decision} | {res$check} | {ifelse(res$blocking, 'yes', 'no')} | {res$status} | {gsub('\\\\|', '/', res$detail)} |"),
        "", "Reproducibility evidence covers 24 of 201 T-100 months (3 single months + 2025-01 to 2026-09). It shows extraction reproducibility for those months and no identified anomalies elsewhere. It does not establish that BTS source data are complete or accurate.")
writeLines(md, path(OUT, "s5_report.md"))
print(as.data.frame(select(res, id, status, check)), right = FALSE)
cat("\n", verdict, "\n", sep = "")
if (nrow(blocking_fail)) quit(status = 1)
