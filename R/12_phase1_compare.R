# =============================================================================
# PGH · Phase 1 — evidence comparisons (amendment 1, P1-1a)
# -----------------------------------------------------------------------------
# Run from the project root. Reads files only; never writes into data/processed,
# outputs/phase1, decisions/ or outputs/phase0b. Results go to outputs/phase1_repro/.
#
#   Rscript R/12_phase1_compare.R frozen
#       The 215 frozen Phase 0B files listed in
#       decisions/evidence/2026-12-11_p1_build0/frozen_0b_hashes.csv still exist
#       and are byte-identical (independent of P1-N01's inventory).
#   Rscript R/12_phase1_compare.R snapshot <name>
#       Copies the current build (data/processed/p1_*, outputs/phase1/p1_*) to
#       outputs/phase1_runs/<name>/ so a later build cannot delete it.
#   Rscript R/12_phase1_compare.R values <build0_dir> <run_dir>
#       Calculated values unchanged: every Build 0 file is present; after dropping
#       ONLY the columns introduced by amendment 1 (source, population; era in the
#       fixed-basket links and chains), columns, column order, row count, row order
#       and every value are identical as written text. Existing era columns are
#       compared. Files new in the run must be the two empty restricted files.
#   Rscript R/12_phase1_compare.R repro <runA_dir> <runB_dir>
#       G9: both manifests list the same files with the same rows and md5, and each
#       file's md5 matches its manifest.
# A run directory has data/ (datasets) and outputs/ (report, checks, manifest,
# dictionary); outputs/phase1_build0 has the same layout. Exit status 1 on FAIL.
# =============================================================================

suppressPackageStartupMessages({ library(readr); library(fs); library(tibble); library(dplyr) })
OUT <- "outputs/phase1_repro"
FROZEN_BASELINE <- "decisions/evidence/2026-12-11_p1_build0/frozen_0b_hashes.csv"
NEW_COLS <- function(dataset) c("source", "population", if (dataset %in% c("p1_fixed_basket_links", "p1_fixed_basket_chains")) "era")
NEW_FILES <- c("p1_fixed_basket_links_db1c_restricted.csv", "p1_fixed_basket_chains_db1c_restricted.csv")
md5 <- function(f) unname(tools::md5sum(f))
rd <- function(f) read_csv(f, col_types = cols(.default = "c"), na = character(), show_col_types = FALSE, progress = FALSE)
res <- list(); add <- function(item, ok, detail = "") res[[length(res) + 1]] <<- tibble(item, status = if (isTRUE(ok)) "PASS" else "FAIL", detail = as.character(detail))
finish <- function(mode) {
  r <- bind_rows(res); dir_create(OUT); f <- path(OUT, paste0("p1_", mode, "_check.csv")); write_csv(r, f)
  print(as.data.frame(r), right = FALSE)
  cat(sprintf("\n%s: %d/%d PASS (written to %s, %s)\n", mode, sum(r$status == "PASS"), nrow(r), f, format(Sys.time(), "%Y-%m-%d %H:%M %Z")))
  if (any(r$status != "PASS")) quit(status = 1)
}
stopifnot_dir <- function(d) if (!dir_exists(path(d, "data"))) { cat("Not a run directory (no data/):", d, "\n"); quit(status = 2) }

args <- commandArgs(trailingOnly = TRUE); mode <- if (length(args)) args[1] else ""

if (mode == "frozen" && length(args) == 1) {
  b <- rd(FROZEN_BASELINE)
  add("baseline lists 215 files", nrow(b) == 215L, paste(nrow(b), "files"))
  present <- file_exists(b$file); same <- present & vapply(seq_len(nrow(b)), function(i) present[i] && md5(b$file[i]) == b$md5[i], logical(1))
  add("all listed files present", all(present), paste(sum(!present), "missing:", paste(head(b$file[!present], 5), collapse = ", ")))
  add("all listed files byte-identical", all(same), paste(sum(same), "/", nrow(b), "identical;", paste(head(b$file[present & !same], 5), collapse = ", ")))
  finish("frozen")
} else if (mode == "snapshot" && length(args) == 2) {
  d <- path("outputs/phase1_runs", args[2])
  if (dir_exists(d)) { cat("Snapshot exists; choose another name:", d, "\n"); quit(status = 2) }
  df <- dir_ls("data/processed", regexp = "/p1_[^/]*\\.csv$"); of <- dir_ls("outputs/phase1", regexp = "/p1_[^/]*$")
  if (!length(df) || !length(of)) { cat("No build to snapshot.\n"); quit(status = 2) }
  dir_create(path(d, c("data", "outputs"))); file_copy(df, path(d, "data", path_file(df))); file_copy(of, path(d, "outputs", path_file(of)))
  ok <- all(md5(df) == md5(path(d, "data", path_file(df)))) && all(md5(of) == md5(path(d, "outputs", path_file(of))))
  add("snapshot copied byte-identical", ok, paste(length(df), "datasets,", length(of), "outputs ->", d)); finish(paste0("snapshot_", args[2]))
} else if (mode == "values" && length(args) == 3) {
  b0 <- args[2]; r1 <- args[3]; stopifnot_dir(b0); stopifnot_dir(r1)
  f0 <- path_file(dir_ls(path(b0, "data"), regexp = "\\.csv$")); f1 <- path_file(dir_ls(path(r1, "data"), regexp = "\\.csv$"))
  add("every Build 0 file present in the run", all(f0 %in% f1), paste(setdiff(f0, f1), collapse = ", "))
  extra <- setdiff(f1, f0)
  add("new files are only the two restricted fixed-basket files", setequal(extra, NEW_FILES), paste(extra, collapse = ", "))
  for (f in intersect(f0, f1)) {
    ds <- sub("(_db1c_restricted)?\\.csv$", "", f); a <- rd(path(b0, "data", f)); b <- rd(path(r1, "data", f))
    drop <- NEW_COLS(ds); miss <- setdiff(drop, names(b)); bb <- b[, setdiff(names(b), drop), drop = FALSE]
    why <- c(if (length(miss)) paste("metadata column missing:", paste(miss, collapse = ",")),
             if (any(drop %in% names(a))) "Build 0 already had a column treated as new",
             if (!identical(names(a), names(bb))) "columns or column order differ",
             if (nrow(a) != nrow(bb)) sprintf("rows %d vs %d", nrow(a), nrow(bb)))
    if (!length(why)) { diffcols <- names(a)[!vapply(names(a), function(k) identical(a[[k]], bb[[k]]), logical(1))]; if (length(diffcols)) why <- paste("values differ in:", paste(diffcols, collapse = ", ")) }
    add(paste("values unchanged:", f), !length(why), if (length(why)) paste(why, collapse = "; ") else paste(nrow(a), "rows;", ncol(a), "columns compared (dropped:", paste(intersect(drop, names(b)), collapse = ","), ")"))
  }
  for (f in intersect(extra, NEW_FILES)) {
    b <- rd(path(r1, "data", f)); e <- rd(path(r1, "data", sub("_db1c_restricted", "", f)))
    add(paste("new restricted file empty with eligible columns:", f), nrow(b) == 0 && identical(names(b), names(e)), paste(nrow(b), "rows"))
  }
  finish("values")
} else if (mode == "repro" && length(args) == 3) {
  A <- args[2]; B <- args[3]; stopifnot_dir(A); stopifnot_dir(B)
  ma <- rd(path(A, "outputs", "p1_manifest.csv")) |> mutate(f = path_file(file)); mb <- rd(path(B, "outputs", "p1_manifest.csv")) |> mutate(f = path_file(file))
  add("same files in both manifests", setequal(ma$f, mb$f), paste(nrow(ma), "vs", nrow(mb)))
  add("same implementation identifier", identical(unique(ma$implementation), unique(mb$implementation)), paste(unique(ma$implementation), "/", unique(mb$implementation)))
  for (d in list(list(A, ma), list(B, mb))) add(paste("files match their manifest:", d[[1]]), all(vapply(seq_len(nrow(d[[2]])), function(i) md5(path(d[[1]], "data", d[[2]]$f[i])) == d[[2]]$md5[i], logical(1))))
  j <- inner_join(ma, mb, by = "f", suffix = c("_a", "_b"))
  for (i in seq_len(nrow(j))) add(paste("identical:", j$f[i]), j$md5_a[i] == j$md5_b[i] && j$rows_a[i] == j$rows_b[i], paste("rows", j$rows_a[i], "/", j$rows_b[i]))
  finish("repro")
} else {
  cat("Usage:\n  Rscript R/12_phase1_compare.R frozen\n  Rscript R/12_phase1_compare.R snapshot <name>\n",
      "  Rscript R/12_phase1_compare.R values <build0_dir> <run_dir>\n  Rscript R/12_phase1_compare.R repro <runA_dir> <runB_dir>\n", sep = "")
  quit(status = 2)
}
