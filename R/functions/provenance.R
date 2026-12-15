# =============================================================================
# PGH · Acquisition provenance (Phase 0B, S1)
# -----------------------------------------------------------------------------
# One field per meaning (decisions/2026-12-11_phase0b_execution_sequence.md §3):
#
#   retrieved_at        when PGH obtained the file
#   retrieved_at_basis  how that is known:
#                         script            time the verified download was moved into place
#                         registered_proxy  manual file; registration time used as a PROXY
#                         attested_date     owner-stated date only (Phase 0A backfill); no time
#   registered_at       when the file was entered in the register (always kept separately)
#   file_mtime          file modification time on disk; informational, NEVER acquisition time
#   source_release      publisher's release stamp where one exists (e.g. DB1C "18SEP2026")
#
# The acquisition register (decisions/evidence/acquisition_register.csv) is
# APPEND-ONLY. Rows are never edited or removed. A file is accepted by the
# pipeline only if its current checksum matches an active register row.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(readr); library(fs); library(tibble) })

REGISTER_FILE <- "decisions/evidence/acquisition_register.csv"
REGISTER_COLS <- c("register_id", "source", "period", "local_file", "url", "bytes", "md5",
                   "retrieved_at", "retrieved_at_basis", "registered_at", "file_mtime",
                   "source_release", "registered_by", "supersedes", "note")
BASIS_VALUES  <- c("script", "registered_proxy", "attested_date")

prov_stamp <- function(t) format(t, "%Y-%m-%d %H:%M:%S %Z")
prov_md5   <- function(p) unname(tools::md5sum(p))

read_register <- function(reg = REGISTER_FILE) {
  if (!file_exists(reg)) {
    return(as_tibble(setNames(replicate(length(REGISTER_COLS), character(), simplify = FALSE),
                              REGISTER_COLS)))
  }
  read_csv(reg, col_types = cols(.default = "c"), na = character(), show_col_types = FALSE)
}

# Append rows; never rewrite existing ones. The file is checked to be unchanged
# in its existing part after the write (append-only guard).
append_register <- function(rows, reg = REGISTER_FILE) {
  rows <- rows |> mutate(across(everything(), as.character))
  rows[is.na(rows)] <- ""
  rows <- rows[, REGISTER_COLS]
  stopifnot(all(rows$retrieved_at_basis %in% BASIS_VALUES))
  if (!file_exists(reg)) {
    dir_create(path_dir(reg))
    write_csv(rows, reg, na = "")
  } else {
    before <- readLines(reg)
    write_csv(rows, reg, append = TRUE, na = "")
    after <- readLines(reg)
    if (!identical(after[seq_along(before)], before))
      stop("Register append-only guard failed: existing rows changed.", call. = FALSE)
  }
  invisible(rows)
}

next_ids <- function(reg_df, n) {
  start <- if (nrow(reg_df)) max(as.integer(reg_df$register_id)) else 0L
  as.character(start + seq_len(n))
}

# Release stamp from a publisher file name, if there is one.
source_release_from_name <- function(file) {
  m <- regmatches(path_file(file),
                  regexpr("(?<=\\.)[0-9]{2}[A-Z]{3}[0-9]{4}(?=\\.csv\\.zip$)", path_file(file),
                          perl = TRUE))
  if (length(m)) m else ""
}

# Active row for a path = the latest row for that path not superseded by a later one.
active_row <- function(reg_df, local_file) {
  r <- reg_df[reg_df$local_file == as.character(local_file), , drop = FALSE]
  if (!nrow(r)) return(r)
  superseded <- reg_df$supersedes[reg_df$supersedes != ""]
  r <- r[!r$register_id %in% superseded, , drop = FALSE]
  r[nrow(r), , drop = FALSE]
}

# ---- Manual files -----------------------------------------------------------
# Register one manual file.
#   basis = "registered_proxy": retrieved_at = registered_at (marked as proxy).
#   basis = "attested_date":    retrieved_at = the owner-stated DATE, no time invented.
# Re-registering identical content is a no-op. Different content at a registered
# path is refused unless supersede = TRUE, which appends a new row that names the
# old one; the old row is kept. supersede + allow_identical records a deliberate
# re-acquisition even when the content is unchanged.
register_manual <- function(local_file, source, period = "", basis = "registered_proxy",
                            attested_date = NULL, supersede = FALSE, allow_identical = FALSE,
                            note = "", reg = REGISTER_FILE, now = Sys.time()) {
  stopifnot(basis %in% c("registered_proxy", "attested_date"), file_exists(local_file))
  if (basis == "attested_date") {
    stopifnot(!is.null(attested_date), grepl("^\\d{4}-\\d{2}-\\d{2}$", attested_date))
  }
  reg_df <- read_register(reg)
  hash   <- prov_md5(local_file)
  prev   <- active_row(reg_df, local_file)
  # allow_identical (with supersede): a deliberate re-acquisition whose content is
  # identical is still recorded as a new acquisition (e.g. T-100 replacement R1).
  if (nrow(prev) && prev$md5 == hash && !(supersede && allow_identical))
    return(list(action = "already registered (no change)", row = prev))
  if (nrow(prev) && !supersede)
    return(list(action = "REFUSED: content differs from registered file; use supersede = TRUE",
                row = prev))
  reg_at <- prov_stamp(now)
  row <- tibble(
    register_id = next_ids(reg_df, 1), source, period, local_file = as.character(local_file),
    url = "manual", bytes = as.character(as.numeric(file_size(local_file))), md5 = hash,
    retrieved_at = if (basis == "attested_date") attested_date else reg_at,
    retrieved_at_basis = basis, registered_at = reg_at,
    file_mtime = prov_stamp(file_info(local_file)$modification_time),
    source_release = source_release_from_name(local_file), registered_by = "owner",
    supersedes = if (nrow(prev)) prev$register_id else "", note)
  append_register(row, reg)
  list(action = if (!nrow(prev)) "registered"
                else if (prev$md5 == hash) "registered (re-acquired, content identical; supersedes earlier row)"
                else "registered (re-acquired, content changed; supersedes earlier row)", row = row)
}

# Check a manual file against the register (chain of custody). Read-only.
verify_registered <- function(local_file, reg = REGISTER_FILE) {
  if (!file_exists(local_file)) return(list(ok = FALSE, status = "file missing", row = NULL))
  prev <- active_row(read_register(reg), local_file)
  if (!nrow(prev)) return(list(ok = FALSE, status = "unregistered", row = NULL))
  if (prev$md5 != prov_md5(local_file))
    return(list(ok = FALSE, status = "checksum changed since registration", row = prev))
  list(ok = TRUE, status = "registered", row = prev)
}

# ---- Script downloads ---------------------------------------------------------
# Download to <dest>.part, validate, move into place, then register with
# basis "script" and retrieved_at = the move time. A failed or interrupted
# download leaves no file at dest and no register row.
# If dest already exists and is registered with a matching checksum, it is
# reused and its ORIGINAL retrieved_at is returned unchanged.
acquire_by_script <- function(url, dest, source, period = "", validate = function(p) TRUE,
                              attempts = 3, fetch = utils::download.file, wait = 5,
                              reg = REGISTER_FILE) {
  if (file_exists(dest)) {
    v <- verify_registered(dest, reg)
    if (v$ok) return(list(ok = TRUE, action = "reused (registered)", row = v$row))
    if (validate(dest) && v$status == "unregistered") {
      return(list(ok = FALSE, action = "REFUSED: unregistered file already at destination", row = NULL))
    }
    file_delete(dest)   # incomplete, corrupt, or checksum changed: fetch again
  }
  part <- paste0(dest, ".part")
  for (i in seq_len(attempts)) {
    if (file_exists(part)) file_delete(part)
    ok <- tryCatch({ fetch(url, part, mode = "wb", quiet = TRUE); TRUE },
                   warning = function(w) FALSE, error = function(e) FALSE)
    if (ok && file_exists(part) && isTRUE(validate(part))) {
      file_move(part, dest)
      moved_at <- Sys.time()
      reg_df <- read_register(reg)
      row <- tibble(
        register_id = next_ids(reg_df, 1), source, period, local_file = as.character(dest),
        url = as.character(url), bytes = as.character(as.numeric(file_size(dest))),
        md5 = prov_md5(dest), retrieved_at = prov_stamp(moved_at), retrieved_at_basis = "script",
        registered_at = prov_stamp(moved_at),
        file_mtime = prov_stamp(file_info(dest)$modification_time),
        source_release = source_release_from_name(dest), registered_by = "script",
        supersedes = "", note = if (i > 1) paste0("succeeded on attempt ", i) else "")
      append_register(row, reg)
      return(list(ok = TRUE, action = "downloaded", row = row))
    }
    if (file_exists(part)) file_delete(part)
    if (i < attempts && wait > 0) Sys.sleep(wait * i)
  }
  list(ok = FALSE, action = paste0("FAILED download (", attempts, " attempts)"), row = NULL)
}

# Fields for a manifest row, taken from the register only (never from file_mtime).
provenance_fields <- function(row) {
  if (is.null(row) || !nrow(row)) {
    return(tibble(retrieved_at = NA_character_, retrieved_at_basis = NA_character_,
                  registered_at = NA_character_, file_mtime = NA_character_,
                  source_release = NA_character_, register_id = NA_character_))
  }
  select(row, retrieved_at, retrieved_at_basis, registered_at, file_mtime, source_release,
         register_id)
}
