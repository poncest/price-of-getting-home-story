# =============================================================================
# PGH · Register manually downloaded files (Phase 0B)
# -----------------------------------------------------------------------------
# Run from the project root RIGHT AFTER each manual download batch:
#
#   Rscript R/01_register_manual.R t100                    # new yearly files in data/raw/t100/
#   Rscript R/01_register_manual.R db1c                    # new monthly zips in data/raw/db1c/
#   Rscript R/01_register_manual.R t100-replace 2025 2026  # R1 replacements (see below)
#   Rscript R/01_register_manual.R t100-validation         # D1/D2 re-downloads in data/raw/t100_validation/
#                                                          #   (T100_YYYY_redownload.csv, T100_YYYY_MM_redownload.csv, ..._allfields.csv)
#   Rscript R/01_register_manual.R benchmark               # D1-d benchmark files in data/raw/benchmark/
#   Rscript R/01_register_manual.R backfill-0a             # one-off (done 2026-12-11)
#
# Registration time is recorded as `registered_at` and used for `retrieved_at`
# only as a PROXY (basis "registered_proxy"). Register promptly after download.
#
# Already-registered files are skipped. A registered file whose content has
# changed is reported and NOT re-registered, except in t100-replace mode.
# The register is append-only: decisions/evidence/acquisition_register.csv
# =============================================================================

source("R/functions/provenance.R")

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else ""
MODES <- c("t100", "db1c", "t100-replace", "t100-validation", "benchmark", "backfill-0a")
if (!mode %in% MODES)
  stop("Usage: Rscript R/01_register_manual.R ", paste(MODES, collapse = " | "), call. = FALSE)

report <- function(res, f) message(sprintf("%-48s %s", path_file(f), res$action))

period_of <- function(f, source) {
  n <- path_file(f)
  switch(source,
    T100            = sub("^T100_([0-9]{4}).*$", "\\1", n),
    DB1C            = sub("^DB1C\\.MARKET\\.([0-9]{6})\\..*$", "\\1", n),
    T100_VALIDATION = if (grepl("^T100_[0-9]{4}_[0-9]{2}_", n)) sub("^T100_([0-9]{4})_([0-9]{2})_.*$", "\\1-\\2", n)
                      else sub("^T100_([0-9]{4})_.*$", "\\1", n),
    "")
}

# Register every not-yet-registered file in a folder (non-recursive).
register_folder <- function(folder, source, pattern, name_check = NULL) {
  files <- dir_ls(folder, regexp = pattern, recurse = FALSE, fail = FALSE)
  if (!length(files)) { message("No files found in ", folder); return(invisible()) }
  for (f in files) {
    if (!is.null(name_check) && !grepl(name_check, path_file(f))) {
      message(sprintf("%-48s SKIPPED: name does not follow the checklist convention", path_file(f)))
      next
    }
    v <- verify_registered(f)
    if (v$ok) { message(sprintf("%-48s already registered", path_file(f))); next }
    if (v$status == "checksum changed since registration") {
      message(sprintf("%-48s CHANGED since registration: not re-registered (investigate)", path_file(f)))
      next
    }
    report(register_manual(f, source = source, period = period_of(f, source),
                           basis = "registered_proxy",
                           note = "registration time used as proxy for download time"), f)
  }
}

if (mode == "backfill-0a") {
  # Phase 0A manual files: download DATE attested by the owner; no time invented.
  ATTESTED <- "2026-12-10"
  m0a <- read_csv("outputs/phase0/acquisition_manifest.csv",
                  col_types = cols(.default = "c"), show_col_types = FALSE) |>
    filter(source %in% c("DB1C", "T100"), status == "acquired")
  stopifnot(nrow(m0a) == 8)
  for (i in seq_len(nrow(m0a))) {
    f <- m0a$local_file[i]
    if (!file_exists(f)) { message(sprintf("%-48s MISSING on disk", path_file(f))); next }
    if (prov_md5(f) != m0a$md5[i]) {
      message(sprintf("%-48s NOT REGISTERED: checksum differs from 0A manifest", path_file(f))); next
    }
    report(register_manual(f, source = m0a$source[i], period = period_of(f, m0a$source[i]),
                           basis = "attested_date", attested_date = ATTESTED,
                           note = paste("Phase 0A backfill; date attested by owner (_STATUS.md);",
                                        "time unknown; md5 matches outputs/phase0/acquisition_manifest.csv")), f)
  }

} else if (mode == "t100-replace") {
  # R1: the 0A file must already be preserved in data/raw/t100/_0a_archive/ with
  # its registered checksum, and the new download saved under the original name.
  years <- args[-1]
  if (!length(years)) stop("Give the years, e.g. t100-replace 2025 2026", call. = FALSE)
  reg_df <- read_register()
  for (y in years) {
    f    <- path("data/raw/t100", glue::glue("T100_{y}.csv"))
    arch <- path("data/raw/t100/_0a_archive", glue::glue("T100_{y}.csv"))
    prev <- active_row(reg_df, f)
    if (!nrow(prev)) { message(sprintf("%-48s REFUSED: no registered original", path_file(f))); next }
    if (!file_exists(arch) || prov_md5(arch) != prev$md5) {
      message(sprintf("%-48s REFUSED: archived 0A copy missing or not identical to register row %s",
                      path_file(f), prev$register_id)); next
    }
    if (!file_exists(f)) { message(sprintf("%-48s REFUSED: new download not found", path_file(f))); next }
    report(register_manual(f, "T100", y, supersede = TRUE, allow_identical = TRUE,
                           note = paste0("R1 replacement download; original register row ", prev$register_id,
                                         " archived at ", arch)), f)
  }

} else if (mode == "t100") {
  register_folder("data/raw/t100", "T100", "\\.csv$", "^T100_[0-9]{4}\\.csv$")
} else if (mode == "db1c") {
  register_folder("data/raw/db1c", "DB1C", "\\.zip$",
                  "^DB1C\\.MARKET\\.[0-9]{6}\\.[0-9]{2}[A-Z]{3}[0-9]{4}\\.csv\\.zip$")
} else if (mode == "t100-validation") {
  register_folder("data/raw/t100_validation", "T100_VALIDATION", "\\.csv$",
                  "^T100_[0-9]{4}(_[0-9]{2})?_(redownload|allfields)\\.csv$")
} else if (mode == "benchmark") {
  register_folder("data/raw/benchmark", "BENCHMARK", "\\.(csv|xlsx|html?)$")
}
