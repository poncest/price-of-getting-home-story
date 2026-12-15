#!/usr/bin/env node
// =============================================================================
// PGH · Phase 5 (PGH_12) — formal outcomes (labels only): independent re-derivation and verifier
// Canonical export: R/20_phase5_export_outcomes.R.
//   node tools/outcomes.mjs                  # verify site/data/outcomes.json (exit 1 on mismatch)
//   node tools/outcomes.mjs --write-preview  # write it when R is unavailable (PREVIEW: build refuses it)
// =============================================================================
import fs from "node:fs";
import crypto from "node:crypto";
import { parseCsv } from "./fares_cleared.mjs";

export const SITE_FILE = "site/data/outcomes.json";
export const R_EXPORTER = "R/20_phase5_export_outcomes.R";
const OUT = "outputs/phase2/stage_b/B1/p2b_outcomes.csv";
const RG1 = "decisions/evidence/2026-12-12_phase2_gate_rg1/p2g_provisional_h0_price.csv";
export const LABELS_OK = ["Supported", "Limited support", "Not supported", "Insufficient evidence"];
const md5 = (p) => crypto.createHash("md5").update(fs.readFileSync(p)).digest("hex");
const readCsv = (p) => parseCsv(fs.readFileSync(p, "utf8"));

export function derive(root = ".") {
  const o = readCsv(`${root}/${OUT}`).map(({ hypothesis, dimension, unit, outcome, rule }) => ({ hypothesis, dimension, unit, outcome, rule }));
  if (o.length !== 26 || !o.every((x) => LABELS_OK.includes(x.outcome))) throw new Error("outcomes: expected 26 valid labels");
  const r = readCsv(`${root}/${RG1}`);
  const sens = ["ISLAND-WIDE", "SJU", "BQN", "PSE"].map((u) => {
    const x = r.filter((y) => y.unit === u);
    if (x.length !== 9 || new Set(x.map((y) => y.final_outcome)).size !== 1) throw new Error(`RG-1 ${u}`);
    const fin = x[0].final_outcome;
    const frozen = o.find((y) => y.hypothesis === "H0" && y.dimension === "price" && y.unit === u).outcome;
    if (fin !== frozen) throw new Error(`RG-1 ${u}: final ${fin} differs from frozen ${frozen}`);
    return { dimension: "price", unit: u, final_outcome: fin, cutoff_sensitive: x[0].cutoff_sensitive.toUpperCase() === "TRUE", sets_total: x.length,
      sets_matching_final: x.filter((y) => y.provisional_outcome === fin).length,
      sets: x.map((y) => ({ cutoffs: y.cutoffs, provisional_outcome: y.provisional_outcome })) };
  });
  return { outcomes: o, h0_cutoff_sensitivity: sens };
}

function main() {
  const v = derive(".");
  if (process.argv.includes("--write-preview")) {
    const doc = { schema_version: "1.0.0", tier: "public", generated_by: "tools/outcomes.mjs --write-preview (PREVIEW; run R/20_phase5_export_outcomes.R)",
      source: "Frozen Phase 2 outcomes (Stage B, run B1) and the Phase 2 gate RG-1 extraction; labels only",
      h0_statement: "Getting home has not become materially harder.",
      h0_note: "Assessed per dimension and unit, never overall. 'Supported' means the measured change lay within the owner-defined small band or favoured travellers; it is not a statistical equivalence claim.",
      ...v };
    fs.writeFileSync(SITE_FILE, JSON.stringify(doc, null, 2) + "\n");
    const man = JSON.parse(fs.readFileSync("site/data/manifest.json", "utf8"));
    man.files = man.files.filter((f) => f.file !== "outcomes.json"); man.files.push({ file: "outcomes.json", md5: md5(SITE_FILE) });
    fs.writeFileSync("site/data/manifest.json", JSON.stringify(man, null, 2) + "\n");
    console.log(`PREVIEW written: ${SITE_FILE}`); return;
  }
  if (!fs.existsSync(SITE_FILE)) { console.error(`OUTCOMES VERIFY FAILED: ${SITE_FILE} missing`); process.exit(1); }
  const site = JSON.parse(fs.readFileSync(SITE_FILE, "utf8"));
  const ok = JSON.stringify({ outcomes: site.outcomes, h0_cutoff_sensitivity: site.h0_cutoff_sensitivity }) === JSON.stringify(v);
  if (site.generated_by !== R_EXPORTER) console.warn(`WARNING: ${SITE_FILE} generated_by = ${site.generated_by} (not the R export): NOT SHAREABLE`);
  if (!ok) { console.error("OUTCOMES VERIFY FAILED: site file differs from the independent re-derivation"); process.exit(1); }
  console.log("OUTCOMES VERIFY PASSED: labels equal the frozen Phase 2 outcomes and RG-1 cut-off sets");
}
if (import.meta.url === `file://${process.argv[1]}`) main();
