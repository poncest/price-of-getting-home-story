// PGH · Phase 5 (W2) — fail-closed tests for the cleared fare tier (node --test tests/phase5/check_cleared.test.mjs)
// Builds a throwaway public tree in a temp folder; every mutation must FAIL the check.
import test from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import crypto from "node:crypto";
import { checkTree, readAllowlist } from "../../tools/check_public.mjs";

const md5 = (s) => crypto.createHash("md5").update(s).digest("hex");
const VALUES = {
  c1: { windows: { start: "2010Q1-2012Q4", end: "2022Q3-2025Q2" }, units: [{ unit: "ISLAND-WIDE", label: "Island-wide", start_usd: 300, end_usd: 200, change_pct: -33 }] },
  c2: { unit: "ISLAND-WIDE", data_end: "2025Q2", quarters: [{ period_q: "2010Q1", usd: 301 }, { period_q: "2025Q2", usd: 199 }] },
  c4: { windows: { start: "2010-2012", end: "2022-2024" }, units: [{ unit: "ISLAND-WIDE", label: "Island-wide", direction: "more uneven", start_pct: 1.1, end_pct: 2.2, change_pct: 100 }, { unit: "BQN", label: "Aguadilla (BQN)", direction: "more uneven" }] },
};
const GEN = "R/17_phase5_export_cleared.R";

function fixture({ values = VALUES, docValues = values, decision = "P5-W1-20261213", gen = GEN, listDecision = "P5-W1-20261213" } = {}) {
  const root = fs.mkdtempSync(path.join(os.tmpdir(), "pgh-p5-"));
  const site = path.join(root, "site");
  fs.mkdirSync(path.join(site, "data"), { recursive: true });
  const list = JSON.stringify({ decision_id: listDecision, values });
  const listPath = path.join(root, "fares_cleared_list.json");
  fs.writeFileSync(listPath, list);
  const doc = { schema_version: "1.0.0", tier: "public", fare_mode: "cleared", generated_by: gen, values: docValues };
  if (decision !== null) doc.decision_id = decision;
  const files = {
    "data/summary.json": JSON.stringify({ schema_version: "1.0.0", tier: "public", price: { direction: "lower" } }),
    "data/fares_cleared.json": JSON.stringify(doc),
  };
  for (const [k, v] of Object.entries(files)) fs.writeFileSync(path.join(site, k), v);
  fs.writeFileSync(path.join(site, "index.html"), "<!DOCTYPE html><title>PGH</title>");
  const manifest = { schema_version: "1.0.0", tier: "public", fare_mode: "cleared", stage_b_crosscheck: "passed",
    fare_disclosure: { decision_id: "P5-W1-20261213", cleared_list_md5: md5(list) },
    files: Object.entries(files).map(([k, v]) => ({ file: k.replace("data/", ""), md5: md5(v) })) };
  fs.writeFileSync(path.join(site, "data/manifest.json"), JSON.stringify(manifest));
  const allow = path.join(root, "ALLOW.txt");
  fs.writeFileSync(allow, ["index.html", "data/summary.json", "data/fares_cleared.json", "data/manifest.json"].join("\n"));
  return { site, allow: readAllowlist(allow), listPath };
}
const run = (fx, opts = {}) => checkTree(fx.site, fx.allow, { clearedList: fx.listPath, requireCleared: true, ...opts });
const has = (r, s) => r.errors.some((e) => e.includes(s));
const clone = (o) => JSON.parse(JSON.stringify(o));

test("clean cleared fixture passes", () => { assert.deepEqual(run(fixture()).errors, []); });

test("uncleared value (C4 number at BQN) fails", () => {
  const v = clone(VALUES); v.c4.units[1].start_pct = 2.4;
  assert.ok(has(run(fixture({ values: v })), "C4 values at BQN"));
});
test("uncleared block (C3 airport quarterly) fails", () => {
  const v = clone(VALUES); v.c3 = { unit: "SJU", quarters: [{ period_q: "2010Q1", usd: 250 }] };
  assert.ok(has(run(fixture({ values: v })), 'uncleared block "c3"'));
});
test("C2 for an airport fails", () => {
  const v = clone(VALUES); v.c2.unit = "PSE";
  assert.ok(has(run(fixture({ values: v })), "island-wide only"));
});
test("DB1C-era quarter fails", () => {
  const v = clone(VALUES); v.c2.quarters.push({ period_q: "2025Q3", usd: 180 });
  assert.ok(has(run(fixture({ values: v })), "after 2025Q2"));
});
test("changed cleared value fails (site differs from the cleared list)", () => {
  const d = clone(VALUES); d.c1.units[0].end_usd = 201;
  assert.ok(has(run(fixture({ docValues: d })), "differ from the cleared list"));
});
test("missing decision ID fails", () => { assert.ok(has(run(fixture({ decision: null })), "decision_id missing")); });
test("wrong decision ID on the list fails", () => { assert.ok(has(run(fixture({ listDecision: "P5-W1-OTHER" })), "cleared list: decision_id wrong")); });
test("cleared list edited after export fails (MD5)", () => {
  const fx = fixture(); const l = JSON.parse(fs.readFileSync(fx.listPath)); l.note = "edited"; fs.writeFileSync(fx.listPath, JSON.stringify(l));
  assert.ok(has(run(fx), "cleared_list_md5"));
});
test("cleared list missing fails", () => { const fx = fixture(); fs.rmSync(fx.listPath); assert.ok(has(run(fx), "cleared list missing")); });
test("number outside values fails", () => {
  const fx = fixture(); const p = path.join(fx.site, "data/fares_cleared.json");
  const o = JSON.parse(fs.readFileSync(p)); o.headline_usd = 249; fs.writeFileSync(p, JSON.stringify(o));
  const m = JSON.parse(fs.readFileSync(path.join(fx.site, "data/manifest.json")));
  m.files = m.files.map((f) => (f.file === "fares_cleared.json" ? { ...f, md5: md5(fs.readFileSync(p)) } : f));
  fs.writeFileSync(path.join(fx.site, "data/manifest.json"), JSON.stringify(m));
  assert.ok(has(run(fx), "numbers outside values"));
});
test("preview file (not from the R export) fails; passes only with the explicit preview flag, with warning", () => {
  const fx = fixture({ gen: "tools/fares_cleared.mjs --write-preview" });
  assert.ok(has(run(fx), "not produced by R/17"));
  const r = run(fx, { allowPreview: true }); assert.deepEqual(r.errors, []); assert.equal(r.warnings.length, 1);
});
test("synthetic file alongside the cleared tier fails", () => {
  const fx = fixture(); fs.writeFileSync(path.join(fx.site, "data/fares_synthetic.json"), JSON.stringify({ tier: "public", synthetic: true }));
  assert.ok(has(run(fx), "fares_synthetic.json must not be present"));
});
test("synthetic mode is refused when the cleared tier is required", () => {
  const fx = fixture(); const mp = path.join(fx.site, "data/manifest.json");
  const m = JSON.parse(fs.readFileSync(mp)); m.fare_mode = "synthetic"; fs.writeFileSync(mp, JSON.stringify(m));
  const r = run(fx); assert.ok(has(r, "requires the cleared fare tier"));
});
test("fare number in another public file still fails in cleared mode", () => {
  const fx = fixture(); const p = path.join(fx.site, "data/summary.json");
  fs.writeFileSync(p, JSON.stringify({ schema_version: "1.0.0", tier: "public", price: { median_fare: 186 } }));
  const m = JSON.parse(fs.readFileSync(path.join(fx.site, "data/manifest.json")));
  m.files = m.files.map((f) => (f.file === "summary.json" ? { ...f, md5: md5(fs.readFileSync(p)) } : f));
  fs.writeFileSync(path.join(fx.site, "data/manifest.json"), JSON.stringify(m));
  assert.ok(has(run(fx), "fare-like key with numeric value"));
});

// ---- C6 (PGH_12; disclosure record §5b): same-route counts and coverage, island-wide and SJU only ----
const C6OK = { windows: { start: "2010Q1-2012Q4", end: "2022Q3-2025Q2" }, check: "DX1 same-route reconciliation (supplementary)",
  units: [{ unit: "ISLAND-WIDE", label: "Island-wide", eligible_routes: 10, routes_lower: 9, routes_higher: 1, routes_unchanged: 0, coverage_start_pct: 90, coverage_end_pct: 91 }] };
const withC6 = (mut) => { const v = clone(VALUES); v.c6 = clone(C6OK); if (mut) mut(v.c6); return v; };

test("C6 clean block passes", () => { assert.deepEqual(run(fixture({ values: withC6() })).errors, []); });
test("C6 counts at an airport other than SJU fail (BQN not cleared)", () => {
  assert.ok(has(run(fixture({ values: withC6((c) => { c.units.push({ ...c.units[0], unit: "BQN", label: "Aguadilla (BQN)" }); }) })), "C6 counts at BQN"));
});
test("C6 passenger-weighted change (extra key) fails", () => {
  assert.ok(has(run(fixture({ values: withC6((c) => { c.units[0].change = -0.2; }) })), "C6 keys"));
});
test("C6 band or route name (extra key) fails", () => {
  assert.ok(has(run(fixture({ values: withC6((c) => { c.units[0].band = "large"; }) })), "C6 keys"));
  assert.ok(has(run(fixture({ values: withC6((c) => { c.units[0].routes = ["XXX-SJU"]; }) })), "C6 keys"));
});
test("C6 non-integer value fails", () => {
  assert.ok(has(run(fixture({ values: withC6((c) => { c.units[0].coverage_start_pct = 93.6; }) })), "C6 non-count value"));
});
test("C6 counts that do not add up fail", () => {
  assert.ok(has(run(fixture({ values: withC6((c) => { c.units[0].routes_lower = 8; }) })), "do not add up"));
});
test("C6 unexpected block key fails", () => {
  assert.ok(has(run(fixture({ values: withC6((c) => { c.weighted_median = -0.24; }) })), "C6 unexpected keys"));
});

// ---- outcomes.json (PGH_12, addendum 3): labels only ----
import { checkOutcomes } from "../../tools/check_public.mjs";
const OUTOK = { tier: "public", outcomes: [{ hypothesis: "H1", dimension: "price", unit: "ISLAND-WIDE", outcome: "Not supported", rule: "rule F" }],
  h0_cutoff_sensitivity: [{ unit: "ISLAND-WIDE", final_outcome: "Limited support", cutoff_sensitive: true, sets_total: 9, sets_matching_final: 8,
    sets: [{ cutoffs: "primary", provisional_outcome: "Limited support" }] }] };
test("outcomes: clean labels-only document passes", () => { assert.deepEqual(checkOutcomes(OUTOK), []); });
test("outcomes: a value or change fails", () => {
  const a = clone(OUTOK); a.outcomes[0].change = -0.25; assert.ok(checkOutcomes(a).some((e) => e.includes("forbidden key")));
  const b = clone(OUTOK); b.outcomes[0].start_value = 249; assert.ok(checkOutcomes(b).length > 0);
});
test("outcomes: fixed-basket link counts fail (C5 not cleared)", () => {
  const a = clone(OUTOK); a.h0_cutoff_sensitivity[0].t1c_links = 28; assert.ok(checkOutcomes(a).some((e) => e.includes("forbidden key")));
  const b = clone(OUTOK); b.h0_cutoff_sensitivity[0].up = 16; assert.ok(checkOutcomes(b).some((e) => e.includes("number not allowed")));
});
test("outcomes: unknown label fails", () => {
  const a = clone(OUTOK); a.outcomes[0].outcome = "Harder"; assert.ok(checkOutcomes(a).some((e) => e.includes("unknown label")));
});
