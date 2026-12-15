# =============================================================================
# PGH · Phase 0B acquisition progress (S3/S4)
# -----------------------------------------------------------------------------
#   Rscript R/03_acquisition_status.R
#
# Read-only. Compares the frozen plan
# (decisions/evidence/2026-12-11_phase0b_acquisition_plan.csv) with the
# acquisition register and the DB1B cache provenance. A period counts as
# acquired only if its file exists AND its checksum matches its register row
# (DB1B: cache checksum matches data/interim/_provenance.csv; zips are deleted after caching).
# Writes outputs/phase0b/acquisition_status.csv; prints a summary by source and
# batch plus every period still outstanding. Never skips or hides a period.
# =============================================================================

source("R/functions/provenance.R")
suppressPackageStartupMessages(library(purrr))

plan <- read_csv("decisions/evidence/2026-12-11_phase0b_acquisition_plan.csv",
                 col_types = cols(.default = "c"), show_col_types = FALSE)
reg  <- read_register()
db1b_prov <- if (file_exists("data/interim/_provenance.csv"))
  read_csv("data/interim/_provenance.csv", col_types = cols(.default = "c"), show_col_types = FALSE) else
  tibble(source = character(), period = character(), local_file = character(), cache_md5 = character())

# Latest non-superseded register row for a source/period whose file verifies.
verified_row <- function(src, per) {
  r <- reg[reg$source == src & reg$period == per, , drop = FALSE]
  if (!nrow(r)) return(NULL)
  superseded <- reg$supersedes[reg$supersedes != ""]
  r <- r[!r$register_id %in% superseded, , drop = FALSE]
  for (i in rev(seq_len(nrow(r)))) if (verify_registered(r$local_file[i])$ok) return(r[i, ])
  NULL
}

status_of <- function(src, per, replacement) {
  if (src == "DB1B") {
    row <- verified_row("DB1B", per)                      # 0B script downloads
    if (!is.null(row)) return(c("acquired", row$retrieved_at_basis, row$register_id))
    p <- db1b_prov[db1b_prov$source == "DB1B" & db1b_prov$period == per, ]
    if (nrow(p) == 1 && file_exists(p$local_file) && prov_md5(p$local_file) == p$cache_md5)
      return(c("acquired (cache)", "script", ""))
    return(c("outstanding", "", ""))
  }
  if (src == "CPI") {
    r <- reg[reg$source == "CPI", ]
    return(if (nrow(r)) c("acquired", r$retrieved_at_basis[nrow(r)], r$register_id[nrow(r)])
           else c("outstanding (B0 re-pull)", "", ""))
  }
  key <- if (src == "T100") substr(per, 1, 4) else per
  row <- verified_row(src, key)
  if (is.null(row)) return(c("outstanding", "", ""))
  if (src == "T100" && startsWith(replacement, "yes") && row$supersedes == "")
    return(c("acquired; R1 replacement outstanding", row$retrieved_at_basis, row$register_id))
  c("acquired", row$retrieved_at_basis, row$register_id)
}

st <- pmap_dfr(list(plan$source, plan$period, plan$replacement_download), function(s, p, r) {
  x <- status_of(s, p, r)
  tibble(source = s, period = p, status = x[1], basis = x[2], register_id = x[3])
})
out <- plan |> select(source, period, mode, batch) |> left_join(st, by = c("source", "period"))

dir_create("outputs/phase0b")
write_csv(out, "outputs/phase0b/acquisition_status.csv")

summary <- out |>
  mutate(done = status %in% c("acquired", "acquired (cache)")) |>
  group_by(source, batch) |>
  summarise(planned = n(), acquired = sum(done), outstanding = sum(!done), .groups = "drop") |>
  arrange(source, batch)
cat("\nPGH Phase 0B acquisition status (", format(Sys.time(), "%Y-%m-%d %H:%M %Z"), ")\n\n", sep = "")
print(as.data.frame(summary), row.names = FALSE)

extra <- reg |> filter(source %in% c("T100_VALIDATION", "BENCHMARK")) |> count(source)
if (nrow(extra)) { cat("\nValidation and benchmark files registered:\n"); print(as.data.frame(extra), row.names = FALSE) }

todo <- out |> filter(!status %in% c("acquired", "acquired (cache)"))
cat(sprintf("\nOutstanding: %d of %d planned periods\n", nrow(todo), nrow(out)))
if (nrow(todo)) print(as.data.frame(select(todo, source, batch, period, status)), row.names = FALSE)
