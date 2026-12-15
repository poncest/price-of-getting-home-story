# =============================================================================
# PGH · Phase 4 (P4-1) — public data contract export
# Writes site/data/{summary,access_windows,seasonal_gap,seasonality_cycle,
# fares_synthetic,manifest}.json from public T-100 Phase 1 datasets only.
# Checks: frozen Stage B constants (always) + frozen Stage B files (required on
# the laptop; the cloud test run passes --no-stage-b and the manifest then says
# "skipped", which the public build checker rejects: fail closed).
#
# Usage (repo root):
#   Rscript R/15_phase4_export_public.R
#   Rscript R/15_phase4_export_public.R --no-stage-b      # test environments only
# =============================================================================
source("R/functions/p4_contract.R")
args <- commandArgs(trailingOnly = TRUE)
processed <- Sys.getenv("PGH_P4_PROCESSED", "data/processed")
stage_b   <- Sys.getenv("PGH_P4_STAGE_B", "outputs/phase2/stage_b/B1")
out_dir   <- Sys.getenv("PGH_P4_SITE_DATA", "site/data")

inp <- p4_read_inputs(processed)
pub <- p4_compute_public(inp)
p4_assert_frozen(pub)
cross <- if ("--no-stage-b" %in% args) "skipped" else {
  if (!dir.exists(stage_b)) stop("Stage B directory not found: ", stage_b, " (use --no-stage-b only in test environments)")
  p4_crosscheck_stage_b(pub, stage_b)
}
files <- p4_build_files(pub, cross)
hits <- unlist(lapply(names(files)[names(files) != ".crosscheck" & names(files) != "fares_synthetic.json"], function(nm) p4_fare_keys(files[[nm]], nm)))
if (length(hits)) stop("Fail closed: fare-like keys with numeric values in public files: ", paste(hits, collapse = ", "))
md5_in <- unname(tools::md5sum(file.path(processed, c("p1_access_monthly.csv", "p1_capacity_seasonality.csv"))))
written <- p4_write_public(files, out_dir, source_note = list(inputs = c("data/processed/p1_access_monthly.csv", "data/processed/p1_capacity_seasonality.csv"), md5 = md5_in))
cat("P4 public export: ", length(written), " files written to ", out_dir, "; frozen constants PASS; Stage B cross-check: ", cross, "\n", sep = "")
