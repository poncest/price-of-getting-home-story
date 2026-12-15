# =============================================================================
# PGH · Phase 5 (PGH_12) — formal outcomes for the Evidence and methods page
# (story spec addendum 3 §C1.5: controlled export, LABELS ONLY).
# Pass-through of the frozen Phase 2 outcome labels plus the frozen RG-1 cut-off
# provisional outcomes for H0-price. No value, change, band or link count is read
# into the output; the only numbers are counts of cut-off sets.
#   outputs/phase2/stage_b/B1/p2b_outcomes.csv                                  (26 outcome labels)
#   decisions/evidence/2026-12-12_phase2_gate_rg1/p2g_provisional_h0_price.csv  (9 cut-off sets x 4 units)
# Writes site/data/outcomes.json and adds it to site/data/manifest.json.
# Order: R/15, then R/17, then R/19, then this script. Independent verifier: node tools/outcomes.mjs
# Usage (repo root, laptop):  Rscript R/20_phase5_export_outcomes.R
# =============================================================================
suppressPackageStartupMessages({ library(readr); library(jsonlite) })
SITE_FILE <- "site/data/outcomes.json"
OUT <- "outputs/phase2/stage_b/B1/p2b_outcomes.csv"
RG1 <- "decisions/evidence/2026-12-12_phase2_gate_rg1/p2g_provisional_h0_price.csv"
LABELS_OK <- c("Supported", "Limited support", "Not supported", "Insufficient evidence")
UNITS <- c("ISLAND-WIDE", "SJU", "BQN", "PSE", "airports vs island-wide")

o <- read_csv(OUT, show_col_types = FALSE, col_types = cols(.default = "c"),
              col_select = c("hypothesis", "dimension", "unit", "outcome", "rule"))
stopifnot(nrow(o) == 26, all(o$outcome %in% LABELS_OK), all(o$unit %in% UNITS),
          all(o$hypothesis %in% c("H0", "H1", "H2", "H3", "H4")))
outcomes <- lapply(seq_len(nrow(o)), function(i) as.list(o[i, ]))

r <- read_csv(RG1, show_col_types = FALSE, col_types = cols(.default = "c"),
              col_select = c("hypothesis", "dimension", "unit", "cutoff_sensitive", "final_outcome", "cutoffs", "provisional_outcome"))
stopifnot(all(r$hypothesis == "H0"), all(r$dimension == "price"), all(r$final_outcome %in% LABELS_OK), all(r$provisional_outcome %in% LABELS_OK))
sens <- lapply(c("ISLAND-WIDE", "SJU", "BQN", "PSE"), function(u) {
  x <- r[r$unit == u, ]; stopifnot(nrow(x) == 9, length(unique(x$final_outcome)) == 1, sum(x$cutoffs == "primary") == 1)
  # the final outcome must equal the frozen Phase 2 outcome
  stopifnot(x$final_outcome[1] == o$outcome[o$hypothesis == "H0" & o$dimension == "price" & o$unit == u])
  list(dimension = "price", unit = u, final_outcome = x$final_outcome[1], cutoff_sensitive = toupper(x$cutoff_sensitive[1]) == "TRUE",
       sets_total = nrow(x), sets_matching_final = sum(x$provisional_outcome == x$final_outcome[1]),
       sets = lapply(seq_len(nrow(x)), function(i) list(cutoffs = x$cutoffs[i], provisional_outcome = x$provisional_outcome[i])))
})

doc <- list(schema_version = "1.0.0", tier = "public", generated_by = "R/20_phase5_export_outcomes.R",
  source = "Frozen Phase 2 outcomes (Stage B, run B1) and the Phase 2 gate RG-1 extraction; labels only",
  h0_statement = "Getting home has not become materially harder.",
  h0_note = "Assessed per dimension and unit, never overall. 'Supported' means the measured change lay within the owner-defined small band or favoured travellers; it is not a statistical equivalence claim.",
  outcomes = outcomes, h0_cutoff_sensitivity = sens)
write_json(doc, SITE_FILE, auto_unbox = TRUE, pretty = TRUE)

man_path <- "site/data/manifest.json"
man <- fromJSON(man_path, simplifyVector = FALSE)
man$files <- Filter(function(f) f$file != "outcomes.json", man$files)
man$files <- c(man$files, list(list(file = "outcomes.json", md5 = unname(tools::md5sum(SITE_FILE)))))
write_json(man, man_path, auto_unbox = TRUE, pretty = TRUE)
cat("P5 outcomes written: ", SITE_FILE, " (26 labels; H0-price cut-off sets for 4 units). Now run: node tools/outcomes.mjs && node tools/check_public.mjs --source\n", sep = "")
