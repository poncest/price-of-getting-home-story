#!/usr/bin/env node
// =============================================================================
// PGH · Phase 5 (W2) — cleared fare tier: independent re-derivation and verifier
// The canonical export is R/17_phase5_export_cleared.R. This file re-derives the
// same cleared statistics from the frozen sources and the owner's decision table
// with separate code, so the two implementations check each other (P5-G2).
//
//   node tools/fares_cleared.mjs                  # verify site/data/fares_cleared.json and
//                                                 # contract/fares_cleared_list.json (exit 1 on mismatch)
//   node tools/fares_cleared.mjs --write-preview  # write both files when R is unavailable.
//                                                 # generated_by marks them PREVIEW; check_public
//                                                 # warns and build_public refuses them (fail closed).
//
// Reads frozen, read-only inputs (never modified):
//   outputs/phase2/stage_b/B1/p2b_assessments.csv  (T1a window medians, T3b fare MRSD)
//   data/processed/p1_fare_cells.csv               (DB1B-era island-wide quarterly medians)
//   contract/fare_disclosure_P5-W1.csv             (owner decision table, 2026-12-13)
// R8 broadest reading: values are passed through and rounded only; no mean, maximum
// or minimum of any fare quantity is computed.
// =============================================================================
import fs from "node:fs";
import crypto from "node:crypto";

export const DECISION_ID = "P5-W1-20261213";
export const DECISION_TABLE = "contract/fare_disclosure_P5-W1.csv";
export const CLEARED_LIST = "contract/fares_cleared_list.json";
export const SITE_FILE = "site/data/fares_cleared.json";
export const R_EXPORTER = "R/17_phase5_export_cleared.R";
const STAGE_B = "outputs/phase2/stage_b/B1/p2b_assessments.csv";
const CELLS = "data/processed/p1_fare_cells.csv";
const UNITS = ["ISLAND-WIDE", "SJU", "BQN", "PSE"];
const LABELS = { "ISLAND-WIDE": "Island-wide", SJU: "San Juan (SJU)", BQN: "Aguadilla (BQN)", PSE: "Ponce (PSE)" };

// Half-up rounding, identical to the R exporter (R's round() is half-to-even; both use floor(x*10^d + 0.5)).
export const roundHalfUp = (x, d = 0) => { const k = 10 ** d; return Math.floor(x * k + 0.5) / k; };

export function parseCsv(text) {
  const rows = []; let row = [], f = "", q = false;
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (q) { if (c === '"') { if (text[i + 1] === '"') { f += '"'; i++; } else q = false; } else f += c; }
    else if (c === '"') q = true;
    else if (c === ",") { row.push(f); f = ""; }
    else if (c === "\n" || c === "\r") { if (c === "\r" && text[i + 1] === "\n") i++; row.push(f); rows.push(row); row = []; f = ""; }
    else f += c;
  }
  if (f.length || row.length) { row.push(f); rows.push(row); }
  const [head, ...body] = rows.filter((r) => r.length > 1 || r[0] !== "");
  return body.map((r) => Object.fromEntries(head.map((h, i) => [h, r[i]])));
}
const readCsv = (p) => parseCsv(fs.readFileSync(p, "utf8"));
const md5 = (p) => crypto.createHash("md5").update(fs.readFileSync(p)).digest("hex");

export const QUALIFICATIONS = {
  "Q-PERIOD": "Fare data end in 2025Q2 (mid-2025); nothing here describes fares after that.",
  "Q-MEASURE": "Median fare paid on mainland-Puerto Rico tickets in the DB1B 10% survey sample, inflation-adjusted to 2024 dollars; taxes included, bag and seat fees excluded.",
  "Q-WINDOWS": "A comparison of two windows: 2010-12 and mid-2022 to mid-2025.",
  "Q-ROUTEMIX": "The data do not establish how much of the fall reflects a change in which markets travellers flew.",
  "Q-IW-LIMITED": "Island-wide, support for the broader price conclusion is limited: it holds under some ways of screening the survey data but not others.",
  "Q-NOT-AFFORDABILITY": "Not a measure of affordability: there are no income data.",
  "Q-SMALL": "Smaller airport: fewer observations.",
  "Q-PSE-OBSERVED": "Ponce: observed median only.",
  "Q-PATH-UNTESTED": "Only the two windows were compared; the quarterly path between them was not tested.",
  "Q-NO-EXTREMES": "No highest, lowest or average quarterly fare is reported.",
  "Q-QUARTERLY": "Quarterly resolution: the typical distance of a quarter's median fare from its annual level.",
  "Q-ONE-QUARTER": "The measure barely registers a change confined to one quarter.",
  "Q-NOT-TRAVELLER": "Measured variation across the year, not the difficulty any individual traveller faced.",
  "Q-FARE-SEAS-WINDOWS": "Fare seasonality windows: 2010-12 and 2022-24.",
  "Q-SUPPLEMENTARY": "Supplementary check, specified after the preregistered tests in a frozen addendum; it changes no preregistered outcome.",
  "Q-COUNTS-ONLY": "Counts of routes and passenger coverage only; no route is named and no route-level or passenger-weighted fare change is shown.",
};
const DX1_COHORT = "outputs/phase5/dx/dx1_market_cohort.csv";
const DX1_COVERAGE = "outputs/phase5/dx/dx1_coverage.csv";
export const C6_UNITS = ["ISLAND-WIDE", "SJU"];

/** Build the cleared payload from frozen sources and the decision table. Throws on any inconsistency. */
export function derive(root = ".") {
  const P = (p) => `${root}/${p}`;
  const dec = readCsv(P(DECISION_TABLE));
  if (!dec.length || !dec.every((d) => d.decision_id === DECISION_ID)) throw new Error("decision table: missing or mixed decision_id");
  const status = (cand, unit) => { const r = dec.find((d) => d.candidate === cand && d.unit === unit); if (!r) throw new Error(`decision table: no row ${cand}/${unit}`); return r; };
  for (const u of UNITS) if (status("C1", u).status !== "cleared") throw new Error(`C1 ${u} not cleared`);
  if (status("C2", "ISLAND-WIDE").status !== "cleared") throw new Error("C2 not cleared");
  for (const u of ["SJU", "BQN", "PSE"]) if (status("C3", u).status !== "not cleared") throw new Error(`C3 ${u} must be not cleared`);
  for (const c of ["C5", "DB1C"]) if (status(c, "ALL").status !== "not cleared") throw new Error(`${c} must be not cleared`);

  const as = readCsv(P(STAGE_B));
  const row = (meas, u) => { const r = as.filter((a) => a.measure === meas && a.unit === u); if (r.length !== 1) throw new Error(`Stage B: ${meas}/${u} rows=${r.length}`); return r[0]; };

  const c1 = UNITS.map((u) => {
    const r = row("T1a F1 window median", u);
    const s = Number(r.start_value), e = Number(r.end_value), ch = Number(r.change);
    if (!(ch < 0) || Math.abs(e / s - 1 - ch) > 1e-9) throw new Error(`T1a ${u}: change inconsistent`);
    return { unit: u, label: LABELS[u], start_usd: roundHalfUp(s), end_usd: roundHalfUp(e), change_pct: roundHalfUp(ch * 100) };
  });

  const cells = readCsv(P(CELLS)).filter((c) => c.unit === "ISLAND-WIDE" && c.era === "DB1B" && c.computed === "TRUE" && c.fare_status === "supported");
  cells.sort((a, b) => (a.period_q < b.period_q ? -1 : 1));
  if (cells.length !== 62 || cells[0].period_q !== "2010Q1" || cells.at(-1).period_q !== "2025Q2") throw new Error(`C2: expected 62 quarters 2010Q1-2025Q2, got ${cells.length}`);
  const c2 = cells.map((c) => ({ period_q: c.period_q, usd: roundHalfUp(Number(c.median_real)) }));

  const c4 = UNITS.map((u) => {
    const r = row("T3b fare MRSD", u), d = status("C4", u);
    const dir = Number(r.direction) > 0 ? "more uneven" : Number(r.direction) < 0 ? "less uneven" : "no material change";
    if (d.status === "cleared" && d.display === "values") {
      const s = Number(r.start_value), e = Number(r.end_value), ch = Number(r.change);
      return { unit: u, label: LABELS[u], direction: dir, start_pct: roundHalfUp(s * 100, 1), end_pct: roundHalfUp(e * 100, 1), change_pct: roundHalfUp(ch * 100) };
    }
    if (d.display !== "direction only") throw new Error(`C4 ${u}: unexpected display ${d.display}`);
    return { unit: u, label: LABELS[u], direction: dir };
  });

  // C6 (disclosure record §5b): counts and coverage only; the DX1 `change` and `band` columns are never read.
  for (const u of C6_UNITS) { const d = status("C6", u); if (d.status !== "cleared" || d.display !== "counts and coverage") throw new Error(`C6 ${u} not cleared as counts`); }
  const coh = readCsv(P(DX1_COHORT)), cov = readCsv(P(DX1_COVERAGE));
  const c6 = C6_UNITS.map((u) => {
    const r = coh.filter((x) => x.id === "DX1-P" && x.unit === u);
    if (r.length !== 1) throw new Error(`DX1-P ${u}: rows=${r.length}`);
    const n = Number(r[0].markets), lo = Number(r[0].markets_lower), hi = Number(r[0].markets_higher), un = Number(r[0].markets_unchanged);
    if (lo + hi + un !== n) throw new Error(`DX1-P ${u}: counts do not add up`);
    const c = (side) => { const x = cov.filter((v) => v.unit === u && v.side === side); if (x.length !== 1) throw new Error(`coverage ${u}/${side}`); const k = Number(x[0].coverage_primary); if (!(k > 0 && k <= 1)) throw new Error(`coverage ${u}/${side} out of range`); return roundHalfUp(k * 100); };
    return { unit: u, label: LABELS[u], eligible_routes: n, routes_lower: lo, routes_higher: hi, routes_unchanged: un, coverage_start_pct: c("start"), coverage_end_pct: c("end") };
  });

  return {
    c1: { windows: { start: "2010Q1-2012Q4", end: "2022Q3-2025Q2" }, units: c1 },
    c2: { unit: "ISLAND-WIDE", data_end: "2025Q2", quarters: c2 },
    c4: { windows: { start: "2010-2012", end: "2022-2024" }, units: c4 },
    c6: { windows: { start: "2010Q1-2012Q4", end: "2022Q3-2025Q2" }, check: "DX1 same-route reconciliation (supplementary)", units: c6 },
  };
}

export function siteDocument(values, generatedBy) {
  return {
    schema_version: "1.0.0", tier: "public", fare_mode: "cleared", decision_id: DECISION_ID, generated_by: generatedBy,
    measure: QUALIFICATIONS["Q-MEASURE"],
    rounding: "C1 and C2 whole dollars; C4 levels one decimal percent; every change is computed from unrounded frozen values, then rounded to a whole percent; C6 coverage whole percent.",
    qualifications: QUALIFICATIONS, values,
  };
}

export function listDocument(values, root = ".") {
  return { decision_id: DECISION_ID, decision_table: DECISION_TABLE, decision_table_md5: md5(`${root}/${DECISION_TABLE}`), values };
}

const stable = (o) => JSON.stringify(o);

/** Switch the public manifest to the cleared tier: drop the synthetic entry, add fares_cleared with its MD5,
 *  record the decision ID and the MD5 of the cleared list, and archive fares_synthetic.json out of site/. */
export function applyManifest(generatedBy) {
  const manPath = "site/data/manifest.json";
  const man = JSON.parse(fs.readFileSync(manPath, "utf8"));
  const syn = "site/data/fares_synthetic.json";
  if (fs.existsSync(syn)) { fs.mkdirSync("design/phase4_archive", { recursive: true }); fs.renameSync(syn, "design/phase4_archive/fares_synthetic.json"); }
  man.files = man.files.filter((f) => f.file !== "fares_synthetic.json" && f.file !== "fares_cleared.json");
  man.files.push({ file: "fares_cleared.json", md5: md5(SITE_FILE) });
  man.fare_mode = "cleared";
  man.fare_disclosure = { decision_id: DECISION_ID, decision_record: "decisions/2026-12-13_phase5_disclosure.md", cleared_list: CLEARED_LIST, cleared_list_md5: md5(CLEARED_LIST), generated_by: generatedBy };
  fs.writeFileSync(manPath, JSON.stringify(man, null, 2) + "\n");
}

function main() {
  const write = process.argv.includes("--write-preview");
  const values = derive(".");
  if (write) {
    const gen = "tools/fares_cleared.mjs --write-preview (PREVIEW; run R/17_phase5_export_cleared.R)";
    fs.writeFileSync(SITE_FILE, JSON.stringify(siteDocument(values, gen), null, 2) + "\n");
    fs.writeFileSync(CLEARED_LIST, JSON.stringify(listDocument(values), null, 2) + "\n");
    applyManifest(gen);
    console.log(`PREVIEW written: ${SITE_FILE}, ${CLEARED_LIST} (not shareable until the R export runs)`);
    return;
  }
  const errs = [];
  if (!fs.existsSync(SITE_FILE)) errs.push(`${SITE_FILE} missing`);
  if (!fs.existsSync(CLEARED_LIST)) errs.push(`${CLEARED_LIST} missing`);
  if (!errs.length) {
    const site = JSON.parse(fs.readFileSync(SITE_FILE, "utf8")), list = JSON.parse(fs.readFileSync(CLEARED_LIST, "utf8"));
    if (stable(site.values) !== stable(values)) errs.push("site values differ from the independent re-derivation");
    if (stable(list.values) !== stable(values)) errs.push("cleared list differs from the independent re-derivation");
    if (site.decision_id !== DECISION_ID || list.decision_id !== DECISION_ID) errs.push("decision_id mismatch");
    if (list.decision_table_md5 !== md5(DECISION_TABLE)) errs.push("decision table changed since export");
    if (site.generated_by !== R_EXPORTER) console.warn(`WARNING: ${SITE_FILE} generated_by = ${site.generated_by} (not the R export): NOT SHAREABLE`);
  }
  if (errs.length) { console.error(`CLEARED FARE VERIFY FAILED:\n  ${errs.join("\n  ")}`); process.exit(1); }
  console.log("CLEARED FARE VERIFY PASSED: values equal the independent re-derivation from frozen sources");
}

if (import.meta.url === `file://${process.argv[1]}`) main();
