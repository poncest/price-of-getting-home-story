# =============================================================================
# PGH · Phase 0B AC02 check 5 — tails diagnostic (remediation; diagnostics only)
# -----------------------------------------------------------------------------
# Implements decisions/2026-12-11_ac02_5_tails_definitions.md T1–T12.
#   Population A: fare-eligible survey records (exactly the screen_rule()
#     records of S9 stage C / S10): upper tail (p50, p95, p99, max real fare),
#     top-10 records, origin concentration (HHI 0-1, top-1, top-3).
#   Population B: T-100 in-scope inbound nonstop passengers (class F, seats > 0):
#     carrier concentration. A DIFFERENT population; never presented as
#     carrier concentration among fare-eligible survey passengers.
# Statistics only where the approved support rules permit; every other cell is
# listed with its existing status. No new exclusion, cap, threshold or
# sensitivity; no H0–H4 statement; D4, D5, S9, S10 not reopened. All value
# outputs RESTRICTED (C18, C37). Writes and invalidates only tails_* files.
# Requires: provenance.R, cpi.R, acquire_0b.R, s5_checks.R, s6_s7.R,
#           wquantile.R, s9.R, s10.R, config_phase0b.R.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble); library(tidyr); library(glue) })

TAILS_VERSION <- "0B-T5-1"
TAILS_PROBS   <- c(0.50, 0.95, 0.99)
TAILS_TOPN    <- 10L
TAILS_SHARE_TOL <- 1e-9
TAILS_S9C_ARCHIVE <- "decisions/evidence/2026-12-11_s9c"
TAILS_V1 <- "not evaluated (incomplete quarter; outside the denominator; V1)"

# ---- Population A statistics (T4–T6), one cell ----------------------------
upper_stats <- function(k) {
  q <- wquantile(k$fare_real, k$Passengers, TAILS_PROBS)
  tibble(records = nrow(k), passengers = sum(k$Passengers), p50_real = q[1], p95_real = q[2], p99_real = q[3], max_real = max(k$fare_real))
}
top_records <- function(k, n = TAILS_TOPN) {
  k$.row <- seq_len(nrow(k)); tot <- sum(k$Passengers)
  k |> arrange(desc(fare_real), desc(Passengers), Origin, .row) |> slice_head(n = n) |>
    transmute(rank = row_number(), fare_real, fare_nominal = fare, Origin, Passengers, passenger_share = Passengers / tot)
}
concentration <- function(group, weight) {
  keep <- !is.na(group); w <- tapply(weight[keep], group[keep], sum); w <- w[w > 0]
  if (!length(w)) return(tibble(groups = 0L, top1_share = NA_real_, top3_share = NA_real_, hhi = NA_real_, share_sum = NA_real_))
  s <- sort(w / sum(w), decreasing = TRUE)
  tibble(groups = length(s), top1_share = s[[1]], top3_share = sum(s[seq_len(min(3, length(s)))]), hhi = sum(s^2), share_sum = sum(s))
}
cell_supported <- function(c) c$fare_status == "supported" & (c$airport == ISLAND | c$in_denominator %in% TRUE)

# All cells (airports + island-wide); statistics only for supported cells (T3).
tails_population_a <- function(cells, kept) {
  up <- list(); top <- list(); oc <- list()
  for (i in seq_len(nrow(cells))) {
    c <- cells[i, ]
    base <- tibble(unit = c$airport, era = c$era, period_q = c$period_q, fare_status = c$fare_status,
                   in_denominator = c$in_denominator, computed = cell_supported(c),
                   note = if (c$fare_status == INCOMPLETE_Q) TAILS_V1 else if (!cell_supported(c)) "not computed: cell not supported under the approved rules" else "")
    if (!base$computed) { up[[i]] <- base; oc[[i]] <- base; next }
    k <- kept[kept$era == c$era & kept$period_q == c$period_q, , drop = FALSE]
    if (c$airport != ISLAND) k <- k[k$airport == c$airport, , drop = FALSE]
    up[[i]] <- bind_cols(base, upper_stats(k))
    top[[length(top) + 1]] <- bind_cols(base[rep(1, min(TAILS_TOPN, nrow(k))), c("unit", "era", "period_q")], top_records(k))
    oc[[i]] <- bind_cols(base, concentration(k$Origin, k$Passengers), missing_origin_passengers = sum(k$Passengers[is.na(k$Origin)]),
                         population = if (c$airport == ISLAND) "fare-eligible survey passengers, mainland origin airports to all qualifying PR airports (not route concentration)"
                                      else "fare-eligible survey passengers, mainland origin airports to this airport")
  }
  list(upper = bind_rows(up), top10 = bind_rows(top), origin = bind_rows(oc))
}

# ---- Population B (T7): T-100 carrier concentration ------------------------
# inb: t100_inbound() rows (all classes); qualifying: discovered airports; month_status: t100_month_status()
tails_population_b <- function(inb, qualifying, month_status, first_q, last_q) {
  qs <- seq(first_q, last_q)
  complete <- vapply(qs, function(q) all(month_status$status[match(ym_of_q(q), month_status$ym)] %in% "complete"), logical(1))
  qs <- qs[complete]
  rows <- inb |> filter(qualifying_row, DEST %in% qualifying) |> mutate(q = q_of_ym(ym)) |> filter(q %in% qs)
  out <- list(); shares <- list()
  for (u in c(qualifying, ISLAND)) for (q in qs) {
    r <- rows[rows$q == q & (u == ISLAND | rows$DEST == u), , drop = FALSE]
    cond <- if (!nrow(r)) "no scheduled service" else if (sum(r$pax, na.rm = TRUE) <= 0) "zero transported passengers" else "service with passengers"
    base <- tibble(unit = u, period_q = q_label(q), condition = cond,
                   population = "T-100 in-scope inbound passengers transported on nonstop segments (class F, seats > 0); not fare-eligible survey passengers")
    if (cond != "service with passengers") { out[[length(out) + 1]] <- base; next }
    out[[length(out) + 1]] <- bind_cols(base, concentration(r$UNIQUE_CARRIER, r$pax), t100_passengers = sum(r$pax, na.rm = TRUE))
    w <- tapply(r$pax, r$UNIQUE_CARRIER, sum); w <- w[w > 0]
    shares[[length(shares) + 1]] <- tibble(unit = u, period_q = q_label(q), carrier = names(w), passengers = as.numeric(w), share = as.numeric(w / sum(w)))
  }
  list(carrier = bind_rows(out), carrier_shares = bind_rows(shares), quarters = q_label(qs))
}

# ---- Disclosure (T8) ---------------------------------------------------------
TAILS_DISCLOSURE <- c(
  tails_upper.csv = "RESTRICTED: upper-tail fare quantiles and maxima (both eras)",
  tails_top10.csv = "RESTRICTED: top-10 fare records (fares, origins)",
  tails_origin_concentration.csv = "RESTRICTED: origin shares and HHI (population A)",
  tails_carrier_concentration.csv = "RESTRICTED: carrier shares and HHI (population B)",
  tails_carrier_shares.csv = "RESTRICTED: carrier-level passenger shares (no individual airline results)",
  tails_summary.csv = "eligible after review: counts of cells computed and not computed (leak-scanned)",
  tails_checks.csv = "eligible after review: check table (leak-scanned)",
  tails_report.md = "eligible after review: report (leak-scanned)")
TAILS_RESTRICTED <- names(TAILS_DISCLOSURE)[startsWith(TAILS_DISCLOSURE, "RESTRICTED")]
TAILS_ELIGIBLE <- names(TAILS_DISCLOSURE)[startsWith(TAILS_DISCLOSURE, "eligible")]
tails_tokens <- function(out) {
  rdn <- function(f) if (file_exists(path(out, f))) read_csv(path(out, f), show_col_types = FALSE, guess_max = 1e5) else tibble()
  u <- rdn("tails_upper.csv"); t <- rdn("tails_top10.csv"); o <- rdn("tails_origin_concentration.csv"); c <- rdn("tails_carrier_concentration.csv"); s <- rdn("tails_carrier_shares.csv")
  leak_tokens(c(t$passenger_share, o$top1_share, o$top3_share, o$hhi, c$top1_share, c$top3_share, c$hhi, s$share),
              c(u$p50_real, u$p95_real, u$p99_real, u$max_real, t$fare_real, t$fare_nominal))
}

# ---- Runner (T9, T10) --------------------------------------------------------
tails_frozen <- function(out) {
  f <- c(dir_ls("decisions", recurse = TRUE, type = "file"), dir_ls(out, type = "file"),
         path("R/functions", c("s9.R", "s10.R", "s11.R")))
  f <- f[file_exists(f) & !grepl("/tails_", f)]
  setNames(vapply(f, prov_md5, ""), f)
}
run_tails <- function(out = "outputs/phase0b", read_fun = read_cache, t100_dir = "data/raw/t100", reg_file = REGISTER_FILE,
                      db1b_prov_file = DB1B_PROV_FILE, db1c_prov_file = DB1C_PROV_FILE, verify_raw_zips = FALSE,
                      approvals_file = APPROVALS_FILE, s9c_archive = TAILS_S9C_ARCHIVE, .test_kept_hook = NULL) {
  dir_create(out)
  old <- dir_ls(out, regexp = "/tails_[^/]*$"); if (length(old)) { file_delete(old[!dir_exists(old)]); if (any(dir_exists(old))) dir_delete(old[dir_exists(old)]) }
  t0 <- Sys.time(); h0 <- tails_frozen(out); ck <- list(); fails <- list()
  add <- function(x) ck[[length(ck) + 1]] <<- x
  nf <- function(id, d) if (nrow(d)) fails[[length(fails) + 1]] <<- mutate(d, across(everything(), as.character), failed_check = id, .before = 1)
  blocked <- function() any(vapply(ck, function(x) isTRUE(x$blocking) && x$status == "FAIL", logical(1)))
  fin <- function(...) tails_finish(out, ck, fails, t0, h0, verify_raw_zips, ...)
  # ---- approvals 1-2 (T1)
  a7 <- valid_approval("d7", out, approvals_file); a4 <- valid_approval("d4", out, approvals_file)
  b_dec <- path(out, "s9b_decision.csv")
  chain <- !is.null(a7) && !is.null(a4) && file_exists(b_dec) && identical(read_csv(b_dec, col_types = cols(.default = "c"), show_col_types = FALSE)$d7_approval_id, a7$approval_id)
  add(chk("T5-G01", "T1 / C24", "Valid S9 approvals 1 (CPI) and 2 (floor); D4 built on the current D7 approval", TRUE, chain,
          if (chain) glue("approval {a7$approval_id}: CPI {a7$decision}; approval {a4$approval_id}: floor {a4$decision}") else "missing, stale or broken approval chain"))
  if (!chain) { nf("T5-G01", tibble(period = "S9 approvals", issue = "invalid")); return(fin()) }
  # ---- inputs (frozen S9 loader; checks relabelled)
  inp <- s9_inputs(read_fun, t100_dir, reg_file, db1b_prov_file, db1c_prov_file, verify_raw_zips,
                   function(x) { x$id <- sub("^S9-", "T5-", x$id); add(x) }, function(id, d) nf(sub("^S9-", "T5-", id), d))
  if (blocked()) return(fin())
  cpi <- cpi_lookup(inp$cm, a7$decision); rule <- a4$decision; qual <- inp$disc$qualifying
  scr <- screen_rule(inp$od, qual, rule, cpi)
  kept <- tryCatch(s10_kept_origin(inp$od, qual, rule, cpi, scr), error = function(e) NULL)
  if (!is.null(.test_kept_hook) && !is.null(kept)) kept <- .test_kept_hook(kept)
  add(chk("T5-I10", "T2", "Origin attached to exactly the screen_rule() records (row-for-row identity)", TRUE, !is.null(kept),
          if (is.null(kept)) "screen re-application differs from screen_rule()" else glue("{nrow(kept)} records")))
  if (is.null(kept)) return(fin())
  integ <- all(is.finite(kept$fare_real) & kept$fare_real > 0 & is.finite(kept$Passengers) & kept$Passengers > 0)
  add(chk("T5-I11", "T9 source integrity", "Every fare-eligible record has a finite, positive real fare and passenger weight (a failure stops the run)", TRUE, integ,
          glue("{sum(!(is.finite(kept$fare_real) & kept$fare_real > 0))} invalid fares; {sum(!(is.finite(kept$Passengers) & kept$Passengers > 0))} invalid weights")))
  if (!integ) { nf("T5-I11", tibble(period = "fare-eligible records", issue = "non-finite or non-positive value")); return(fin()) }
  cells_air <- rule_cells(scr, inp$grid, inp$eq, inp$src, RULES[[rule]]); cells_isl <- island_cells(scr, inp$eq, inp$src)
  # ---- reproduce S9 stage C (T3)
  s9c <- read_csv(path(s9c_archive, "s9c_coverage_cells.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)
  cmp <- full_join(cells_air |> transmute(airport, era, period_q, st_new = fare_status, den_new = as.character(in_denominator), pax_new = sampled_pax),
                   s9c |> transmute(airport, era, period_q, st_old = fare_status, den_old = in_denominator, pax_old = as.numeric(sampled_pax)),
                   by = c("airport", "era", "period_q")) |>
    mutate(fare_q = !(st_old %in% INCOMPLETE_Q),
           same = coalesce(!is.na(st_new) & !is.na(st_old) & st_new == st_old & toupper(den_new) == toupper(den_old) &
                             (!fare_q | (!is.na(pax_new) & !is.na(pax_old) & pax_new == pax_old)), FALSE))
  add(chk("T5-I09", "T3", "Recomputed airport-cell statuses, denominator flags and sampled passengers reproduce archived S9 stage C (incomplete quarters on status only, V1)", TRUE,
          all(cmp$same), glue("{sum(cmp$same)}/{nrow(cmp)} cells reproduce")))
  if (!all(cmp$same)) { nf("T5-I09", cmp |> filter(!same) |> transmute(period = paste(airport, era, period_q), issue = "differs from s9c")); return(fin()) }
  # ---- population A
  cells <- bind_rows(select(cells_air, airport, era, period_q, in_denominator, fare_status),
                     select(cells_isl, airport, era, period_q, in_denominator, fare_status))
  pa <- tails_population_a(cells, kept)
  acc <- nrow(pa$upper) == nrow(s9c) + nrow(cells_isl) && nrow(pa$origin) == nrow(pa$upper) &&
    setequal(paste(pa$upper$unit[pa$upper$unit != ISLAND], pa$upper$era[pa$upper$unit != ISLAND], pa$upper$period_q[pa$upper$unit != ISLAND]),
             paste(s9c$airport, s9c$era, s9c$period_q))
  add(chk("T5-A01", "T3 / T12", "Every expected cell accounted for (S9 stage C airport cells plus island-wide cells; nothing dropped)", TRUE, acc,
          glue("{nrow(pa$upper)} cells listed ({nrow(s9c)} airport, {nrow(cells_isl)} island-wide); {sum(pa$upper$computed)} with statistics")))
  # ---- population B (T-100 rescan of the registered, custody-checked files)
  t100_files <- dir_ls(t100_dir, regexp = "/T100_[0-9]{4}\\.csv$", recurse = FALSE)
  scans <- lapply(t100_files, scan_t100_file)
  mstat <- t100_month_status(bind_rows(lapply(scans, `[[`, "month_rows")), ym_parse(T100_FIRST_MONTH), ym_parse(T100_EXPECTED_LATEST))
  inb <- t100_inbound(bind_rows(lapply(scans, `[[`, "inscope"))); rm(scans)
  pb <- tails_population_b(inb, qual, mstat, q_parse(DB1B_FIRST_QUARTER), q_of_ym(ym_parse(T100_EXPECTED_LATEST)))
  sums <- c(pa$origin$share_sum[pa$origin$computed], pb$carrier$share_sum[!is.na(pb$carrier$share_sum)])
  add(chk("T5-A02", "T6 / T7", "Origin and carrier shares sum to 1 in every computed cell", TRUE, length(sums) > 0 && all(abs(sums - 1) <= TAILS_SHARE_TOL),
          glue("{sum(pa$origin$computed)} origin cells; {sum(!is.na(pb$carrier$share_sum))} carrier cells")))
  add(chk("T5-B01", "T7", "T-100 carrier concentration: quarters with complete months; conditions kept (C5)", FALSE, NA,
          glue("{length(pb$quarters)} quarters; {paste(names(table(pb$carrier$condition)), as.integer(table(pb$carrier$condition)), sep = ': ', collapse = '; ')}")))
  if (blocked()) return(fin())
  write_csv(pa$upper, path(out, "tails_upper.csv")); write_csv(pa$top10, path(out, "tails_top10.csv"))
  write_csv(pa$origin, path(out, "tails_origin_concentration.csv")); write_csv(pb$carrier, path(out, "tails_carrier_concentration.csv"))
  write_csv(pb$carrier_shares, path(out, "tails_carrier_shares.csv"))
  summ <- bind_rows(pa$upper |> mutate(population = "A: fare-eligible survey passengers") |> count(population, unit, era, fare_status, computed, name = "cells"),
                    pb$carrier |> mutate(population = "B: T-100 inbound nonstop passengers", era = "T-100", fare_status = condition, computed = condition == "service with passengers") |>
                      count(population, unit, era, fare_status, computed, name = "cells"))
  write_csv(summ, path(out, "tails_summary.csv"))
  fin(summ = summ, rule = rule, cpi_method = a7$decision)
}
tails_finish <- function(out, ck, fails, t0, h0, verify_raw_zips, summ = NULL, rule = NULL, cpi_method = NULL) {
  h1 <- tails_frozen(out); same <- identical(h0, h1)
  ck[[length(ck) + 1]] <- chk("T5-N01", "T9", "Frozen code, approvals, evidence and outputs byte-identical; only tails_* written", TRUE, same, glue("{length(h1)} files compared"))
  res <- bind_rows(ck); bf <- filter(res, blocking, status == "FAIL")
  verdict <- if (nrow(bf)) "BLOCKED — blocking checks not passed (fail-closed: no result tables)" else "COMPLETED — all blocking checks passed"
  if (nrow(bf)) for (f in c(TAILS_RESTRICTED, "tails_summary.csv")) if (file_exists(path(out, f))) file_delete(path(out, f))
  rep <- c("# PGH · Phase 0B AC02 check 5 — tails diagnostic", "",
           glue("Generated {format(Sys.time(), '%Y-%m-%d %H:%M %Z')} by R/10_phase0b_tails.R ({TAILS_VERSION}; {round(as.numeric(difftime(Sys.time(), t0, units = 'secs')))} s; raw zips re-hashed: {verify_raw_zips})."),
           "Definitions: `decisions/2026-12-11_ac02_5_tails_definitions.md` T1–T12.", "",
           "**DIAGNOSTIC ONLY.** No exclusion, cap or threshold was applied or changed; no H0–H4 statement. Values are in RESTRICTED files only (C18, C37); DB1C figures are provisional (`V_Yield` UNRESOLVED). ",
           "Population A (fare-eligible survey passengers: upper tail, top-10 records, origin concentration) and population B (T-100 inbound nonstop passengers: carrier concentration) are different populations. ",
           "Island-wide origin concentration is not route concentration. Statistics exist only where the approved support rules permit; other cells keep their status.", "",
           if (!is.null(summ)) c(glue("Primary floor {rule}; CPI {cpi_method}."), "", "## Cells (counts only)", "", "| Population | Unit | Era | Status / condition | Statistics | Cells |", "|---|---|---|---|---|---|",
                                 glue("| {summ$population} | {summ$unit} | {summ$era} | {summ$fare_status} | {ifelse(summ$computed, 'computed', 'not computed')} | {summ$cells} |"), ""),
           glue("## Run verdict: {verdict}"), "", "| ID | Decision | Check | Blocking | Status | Detail |", "|---|---|---|---|---|---|",
           glue("| {res$id} | {res$decision} | {res$check} | {ifelse(res$blocking, 'yes', 'no')} | {res$status} | {gsub('\\\\|', '/', res$detail)} |"))
  write_csv(res, path(out, "tails_checks.csv")); writeLines(rep, path(out, "tails_report.md"))
  console <- c(capture.output(print(as.data.frame(res[, c("id", "status", "check")]), right = FALSE)), "", verdict)
  if (!nrow(bf)) {
    tok <- tails_tokens(out)
    s <- bind_rows(leak_scan_files(path(out, TAILS_ELIGIBLE), tok), tibble(file = "<console>", hits = length(leak_scan_text(console, tok))))
    if (sum(s$hits) > 0) {
      for (f in c(names(TAILS_DISCLOSURE), "tails_disclosure_manifest.csv")) if (file_exists(path(out, f))) file_delete(path(out, f))
      fd <- path(out, "tails_failed_run"); dir_create(fd); write_csv(mutate(s, file = path_file(file), failed_check = "T5-L01", .before = 1), path(fd, "failure_evidence.csv"))
      v <- "BLOCKED — restricted-value leak detected (C37): all tails outputs removed"; writeLines(c("# PGH · tails diagnostic — BLOCKED", "", v), path(out, "tails_report.md"))
      return(list(checks = res, blocking_fail = TRUE, verdict = v, console = v))
    }
    write_csv(tibble(file = names(TAILS_DISCLOSURE), classification = unname(TAILS_DISCLOSURE),
                     rule = "C18/C37: RESTRICTED files private; aggregate shares and HHIs not cleared for publication; eligible files leak-scanned"),
              path(out, "tails_disclosure_manifest.csv"))
  } else if (length(fails)) { fd <- path(out, "tails_failed_run"); dir_create(fd); write_csv(bind_rows(fails), path(fd, "failure_evidence.csv")) }
  list(checks = res, blocking_fail = nrow(bf) > 0, verdict = verdict, console = console)
}
