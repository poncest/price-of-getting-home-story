# =============================================================================
# Scaffold for: price-of-getting-home  (project code: PGH)
# Lives in the repo root and is version-controlled, so the structure is reproducible.
# Run it either from inside the project folder, or from its parent (first time).
# Safe to re-run: fs::dir_create() and the file checks below never overwrite.
# =============================================================================

library(fs)

root <- if (path_file(path_wd()) == "price-of-getting-home") "." else "price-of-getting-home"

dirs <- c(
  # --- R analysis ---------------------------------------------------------
  "R",                       # numbered pipeline scripts: 00_, 01_, 02_ ...
  "R/functions",             # helpers sourced by the pipeline
  "decisions",               # dated, reproducible decision records (.R / .md)

  # --- data (raw + interim never committed) ------------------------------
  "data/raw/db1b",           # DB1B Market zips, 2010Q1–2025Q2
  "data/raw/db1c",           # DB1C Market monthly zips, Jul 2025+
  "data/raw/t100",           # T-100 Domestic Segment (All Carriers) CSVs
  "data/raw/cpi",            # CPI pulls, dated
  "data/interim",            # PR-filtered parquet cache
  "data/processed",          # small validated aggregates (committed)

  # --- outputs ------------------------------------------------------------
  "outputs/phase0",          # diagnostic tables from 00_
  "outputs/figures",         # exploratory ggplot (not the story)

  # --- JSON contract -> D3 story -> tests ----------------------------------
  "contract",                # JSON schema + contract docs
  "site",                    # what Netlify publishes
  "site/data",               # JSON written by R, read by D3
  "site/js",
  "site/css",
  "tests",                   # Playwright specs

  # --- writing ------------------------------------------------------------
  "docs"                     # case study, executive brief, Phase 0 memo
)

dir_create(path(root, dirs))

# Keep empty folders visible in git
gitkeep_dirs <- c("data/processed", "decisions", "contract", "site/data", "tests")
file_create(path(root, gitkeep_dirs, ".gitkeep"))

# --- top-level governance files (created empty only if missing) -----------
for (f in c("README.md", "_PLAN.md", "_STATUS.md", "DATA_SOURCES.md")) {
  p <- path(root, f)
  if (!file_exists(p)) writeLines(c(paste0("# ", path_ext_remove(f)), ""), p)
}

# --- .gitignore -----------------------------------------------------------
gi <- path(root, ".gitignore")
if (!file_exists(gi)) writeLines(c(
  "# R",
  ".Rproj.user/", ".Rhistory", ".RData", ".Ruserdata",
  "",
  "# Data: raw and interim stay local (large, re-downloadable)",
  "data/raw/**", "!data/raw/**/.gitkeep",
  "data/interim/",
  "outputs/phase0/",
  "",
  "# Node / Playwright",
  "node_modules/", "test-results/", "playwright-report/",
  "",
  "# OS",
  ".DS_Store"
), gi)

# --- RStudio project file -------------------------------------------------
rproj <- path(root, "price-of-getting-home.Rproj")
if (!file_exists(rproj)) writeLines(c(
  "Version: 1.0", "",
  "RestoreWorkspace: No", "SaveWorkspace: No", "AlwaysSaveHistory: No", "",
  "EnableCodeIndexing: Yes", "UseSpacesForTab: Yes", "NumSpacesForTab: 2",
  "Encoding: UTF-8", "", "AutoAppendNewline: Yes", "StripTrailingWhitespace: Yes"
), rproj)

dir_tree(root, recurse = 2)
