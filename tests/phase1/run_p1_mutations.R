# =============================================================================
# PGH · Phase 1 mutation check (offline, synthetic data only)
# Run from the project root:   Rscript tests/phase1/run_p1_mutations.R
# Each mutation copies R/functions/p1_measures.R to a temporary file, applies
# one deliberate defect (every pattern must occur exactly once) and runs
# tests/phase1/run_p1_tests.R against it (PGH_P1_SRC). Expect every mutation
# detected. The real R/functions/p1_measures.R is never modified.
# =============================================================================

suppressPackageStartupMessages({ library(tibble); library(dplyr); library(readr); library(fs) })
src <- readLines("R/functions/p1_measures.R", warn = FALSE) |> paste(collapse = "\n")
M <- list(
  M01 = list("cross-era guard disabled (R1/K3)", c('if (length(e) > 1) stop("R1/K3' = 'if (FALSE) stop("R1/K3')),
  M02 = list("C3 uses market-level medians", c("c3_reweighted_common = fb$value," = "c3_reweighted_common = sum(s1[bk] * tapply(b2$fare_real, b2$market, median)[bk]) / fb$m1 - 1,")),
  M03 = list("chain interpolates across a missing link", c('else { seg <- seg + 1L; active <- TRUE; ref <- y; v <- c(100, 100, 100)' = 'else if (active) { st <- "linked" } else { seg <- seg + 1L; active <- TRUE; ref <- y; v <- c(100, 100, 100)')),
  M04 = list("DB1C fares written to eligible files (R2)", c('write_csv(df[df$era == "DB1B", , drop = FALSE], f1, na = "")' = 'write_csv(df, f1, na = "")')),
  M05 = list("R8 guard disabled", c('if (length(bad)) stop("R8' = 'if (FALSE) stop("R8')),
  M06 = list("unsupported cells computed (Q7)", c('p1_cell_supported <- function(c) c$fare_status == "supported" & (c$unit == ISLAND | c$in_denominator %in% TRUE)' = 'p1_cell_supported <- function(c) c$fare_status %in% c("supported", "insufficient sample", INCOMPLETE_Q)')),
  M07 = list("S9 stage C anchor not enforced", c("TRUE, all(cmp$same)," = "TRUE, TRUE,")),
  M08 = list("partial era-years get annual values (Q9)", c('n_q != 4L ~ "partial era-year (not eligible)",\n                                                    sampled_pax_year == 0' = 'sampled_pax_year == 0')),
  M09 = list("scheduled departures used as performed (Q11)", c("departures_performed = sum(d$deps, na.rm = TRUE)" = "departures_performed = sum(d$sched, na.rm = TRUE)")),
  M10 = list("non-interference check disabled", c('TRUE, same, glue("{length(h1)} files compared")' = 'TRUE, TRUE, glue("{length(h1)} files compared")')),
  M11 = list("era not added to fixed-basket links (plan §4, amendment 1)", c('p1_fixed_basket_links = list(era_const = "DB1B", source = "era", population = "A")' = 'p1_fixed_basket_links = list(source = "era", population = "A")')),
  M12 = list("blank population values (plan §4, amendment 1)", c('df$population <- rep(unname(P1_POP[m$population]), nrow(df))' = 'df$population <- rep("", nrow(df))')))
res <- list()
for (id in names(M)) {
  s <- src; ok_pat <- TRUE
  for (k in seq_along(M[[id]][[2]])) {
    pat <- names(M[[id]][[2]])[k]; n <- lengths(regmatches(s, gregexpr(pat, s, fixed = TRUE)))
    if (n != 1) { ok_pat <- FALSE; break }
    s <- sub(pat, M[[id]][[2]][[k]], s, fixed = TRUE)
  }
  if (!ok_pat) { res[[id]] <- tibble(id, mutation = M[[id]][[1]], result = "PATTERN NOT FOUND ONCE"); cat(id, "PATTERN NOT FOUND ONCE\n"); next }
  f <- tempfile(fileext = ".R"); writeLines(s, f)
  st <- system2("Rscript", "tests/phase1/run_p1_tests.R", env = paste0("PGH_P1_SRC=", f), stdout = FALSE, stderr = FALSE)
  res[[id]] <- tibble(id, mutation = M[[id]][[1]], result = if (st != 0) "DETECTED" else "NOT DETECTED")
  cat(id, res[[id]]$result, "\n")
}
out <- bind_rows(res); print(as.data.frame(out), right = FALSE)
write_csv(out, "tests/phase1/last_p1_mutations.csv")
cat(sprintf("\n%d/%d mutations detected\n", sum(out$result == "DETECTED"), nrow(out)))
if (any(out$result != "DETECTED")) quit(status = 1)
