#!/usr/bin/env node
// =============================================================================
// PGH · Phase 5 (PGH_12) — public seat context: independent re-derivation and verifier
// Canonical export: R/19_phase5_export_context.R. This file re-reads the same closed DX
// outputs with separate code and checks the site file against them (tolerance 1e-12).
//   node tools/seats_context.mjs                  # verify site/data/seats_context.json (exit 1 on mismatch)
//   node tools/seats_context.mjs --write-preview  # write it when R is unavailable; generated_by marks
//                                                 # it PREVIEW: check_public warns, build_public refuses.
// Public T-100 values only; pass-through, no estimate computed.
// =============================================================================
import fs from "node:fs";
import crypto from "node:crypto";
import { parseCsv } from "./fares_cleared.mjs";

export const SITE_FILE = "site/data/seats_context.json";
export const R_EXPORTER = "R/19_phase5_export_context.R";
const DX = "outputs/phase5/dx/";
const readCsv = (p) => parseCsv(fs.readFileSync(p, "utf8"));
const md5 = (p) => crypto.createHash("md5").update(fs.readFileSync(p)).digest("hex");
const SUPP = "Supplementary check, specified after the preregistered tests in a frozen addendum; it changes no preregistered outcome.";

export function derive(root = ".") {
  const P = (f) => `${root}/${DX}${f}`;
  const chk = readCsv(P("dx3_comparability_checks.csv"));
  if (chk.length !== 5 || !chk.every((c) => c.pass === "TRUE")) throw new Error("DX3 comparability checks not all TRUE");
  const w = readCsv(P("dx3_windows.csv"));
  const scope = (s, label) => {
    const r = w.filter((x) => x.scope === s); if (r.length !== 1 || r[0].years_ok !== "6") throw new Error(`dx3 ${s}`);
    const n = (k) => Number(r[0][k]);
    return { scope: s, label, seats_start: n("seats_start"), seats_end: n("seats_end"), seats_change: n("seats_change"), amp_start: n("amp_start"), amp_end: n("amp_end"), amp_change: n("amp_change") };
  };
  const bench = [scope("pr_in", "Puerto Rico (from the US mainland)"), scope("national", "US domestic (50 states and DC)")];
  const acc = JSON.parse(fs.readFileSync(`${root}/site/data/access_windows.json`, "utf8"));
  const iw = acc.units.find((u) => u.unit === "ISLAND-WIDE");
  if (bench[0].seats_start !== iw.seats.start || bench[0].seats_end !== iw.seats.end) throw new Error("PR window seats differ from access_windows.json (frozen T2a)");
  const m = readCsv(P("dx2b_months.csv")).filter((x) => x.unit === "ISLAND-WIDE").sort((a, b) => Number(a.month) - Number(b.month));
  if (m.length !== 12 || m.some((x, i) => Number(x.month) !== i + 1 || x.years_start !== "3" || x.years_end !== "3")) throw new Error("dx2b months incomplete");
  if (m.filter((x) => x.group === "lean").length !== 3 || m.filter((x) => x.group === "peak").length !== 3) throw new Error("dx2b groups");
  const sm = readCsv(P("dx2b_summary.csv")).filter((x) => x.unit === "ISLAND-WIDE");
  if (sm.length !== 1) throw new Error("dx2b summary");
  const all = readCsv(P("dx2b_months.csv"));
  const lost = Object.fromEntries(["SJU", "BQN", "PSE"].map((u) => { const x = all.filter((r) => r.unit === u); if (x.length !== 12) throw new Error(`dx2b ${u}`); return [u, x.filter((r) => Number(r.seats_change) < 0).map((r) => Number(r.month)).sort((a, b) => a - b)]; }));
  return {
    airport_months_fewer_seats: lost,
    benchmark: { windows: { start: "2010-2012", end: "2023-2025" }, units: bench },
    months: { unit: "ISLAND-WIDE", lean_median_change: Number(sm[0].lean_median_change), peak_median_change: Number(sm[0].peak_median_change), every_month_gained: sm[0].every_month_gained === "TRUE",
      months: m.map((x) => ({ month: Number(x.month), seats_start: Number(x.seats_start), seats_end: Number(x.seats_end), seats_change: Number(x.seats_change), group: x.group })) },
  };
}

/** Deep compare with numeric tolerance (R writes 15 significant digits). */
export function same(a, b, path = "") {
  if (typeof a === "number" && typeof b === "number") return Math.abs(a - b) <= 1e-12 * Math.max(1, Math.abs(a)) ? [] : [`${path}: ${a} vs ${b}`];
  if (a && b && typeof a === "object" && typeof b === "object") {
    const keys = new Set([...Object.keys(a), ...Object.keys(b)]);
    return [...keys].flatMap((k) => (k in a && k in b ? same(a[k], b[k], `${path}/${k}`) : [`${path}/${k}: missing on one side`]));
  }
  return a === b ? [] : [`${path}: ${JSON.stringify(a)} vs ${JSON.stringify(b)}`];
}

function main() {
  const v = derive(".");
  if (process.argv.includes("--write-preview")) {
    const doc = { schema_version: "1.0.0", tier: "public", generated_by: "tools/seats_context.mjs --write-preview (PREVIEW; run R/19_phase5_export_context.R)",
      source: "BTS T-100 Domestic Segment, scheduled passenger service; values passed through from the closed DX extension (decisions/2026-12-13_phase5_dx_results.md)",
      supplementary: SUPP,
      benchmark: { windows: v.benchmark.windows, statistic: "median of the window: annual scheduled seats; seasonal amplitude = busiest minus leanest month as a share of the average month", units: v.benchmark.units },
      months: { unit: "ISLAND-WIDE", windows: { start: "2010-2012", end: "2023-2025" }, groups: "lean and peak = the three months with the lowest and highest 2010-12 share of the year",
        lean_median_change: v.months.lean_median_change, peak_median_change: v.months.peak_median_change, every_month_gained: v.months.every_month_gained, months: v.months.months },
      airport_months_fewer_seats: v.airport_months_fewer_seats };
    fs.writeFileSync(SITE_FILE, JSON.stringify(doc, null, 2) + "\n");
    const man = JSON.parse(fs.readFileSync("site/data/manifest.json", "utf8"));
    man.files = man.files.filter((f) => f.file !== "seats_context.json"); man.files.push({ file: "seats_context.json", md5: md5(SITE_FILE) });
    fs.writeFileSync("site/data/manifest.json", JSON.stringify(man, null, 2) + "\n");
    console.log(`PREVIEW written: ${SITE_FILE} (not shareable until the R export runs)`);
    return;
  }
  if (!fs.existsSync(SITE_FILE)) { console.error(`SEAT CONTEXT VERIFY FAILED: ${SITE_FILE} missing`); process.exit(1); }
  const site = JSON.parse(fs.readFileSync(SITE_FILE, "utf8"));
  const errs = [...same(site.airport_months_fewer_seats, v.airport_months_fewer_seats, "airport_months_fewer_seats"), ...same(site.benchmark.units, v.benchmark.units, "benchmark"),
    ...same({ l: site.months.lean_median_change, p: site.months.peak_median_change, e: site.months.every_month_gained, m: site.months.months },
            { l: v.months.lean_median_change, p: v.months.peak_median_change, e: v.months.every_month_gained, m: v.months.months }, "months")];
  if (site.generated_by !== R_EXPORTER) console.warn(`WARNING: ${SITE_FILE} generated_by = ${site.generated_by} (not the R export): NOT SHAREABLE`);
  if (errs.length) { console.error(`SEAT CONTEXT VERIFY FAILED:\n  ${errs.join("\n  ")}`); process.exit(1); }
  console.log("SEAT CONTEXT VERIFY PASSED: values equal the independent re-derivation from the DX outputs");
}
if (import.meta.url === `file://${process.argv[1]}`) main();
