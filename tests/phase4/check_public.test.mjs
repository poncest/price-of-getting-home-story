// PGH · Phase 4 — tests for the fail-closed public check (node --test tests/phase4/)
// Builds a throwaway public tree in a temp folder; every mutation must FAIL the check.
import test from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import crypto from "node:crypto";
import { checkTree, readAllowlist } from "../../tools/check_public.mjs";

const md5 = (s) => crypto.createHash("md5").update(s).digest("hex");
function fixture({ cross = "passed" } = {}) {
  const root = fs.mkdtempSync(path.join(os.tmpdir(), "pgh-pub-"));
  const site = path.join(root, "site");
  fs.mkdirSync(path.join(site, "data"), { recursive: true });
  fs.mkdirSync(path.join(site, "js"), { recursive: true });
  const files = {
    "data/summary.json": JSON.stringify({ schema_version: "1.0.0", tier: "public", price: { direction: "lower" }, access: { seats_change: 0.63 } }),
    "data/fares_synthetic.json": JSON.stringify({ schema_version: "1.0.0", tier: "public", synthetic: true, p1a: { schematic_start: 110, schematic_end: 90 }, p1b: { line: [{ t: 2010, v: 100 }, { t: 2025.47, v: 82 }] } }),
  };
  for (const [k, v] of Object.entries(files)) fs.writeFileSync(path.join(site, k), v);
  fs.writeFileSync(path.join(site, "index.html"), "<!DOCTYPE html><title>PGH</title>");
  fs.writeFileSync(path.join(site, "js/app.js"), "export const x = 1;");
  const manifest = { schema_version: "1.0.0", tier: "public", fare_mode: "synthetic", stage_b_crosscheck: cross,
    files: Object.entries(files).map(([k, v]) => ({ file: k.replace("data/", ""), md5: md5(v) })) };
  fs.writeFileSync(path.join(site, "data/manifest.json"), JSON.stringify(manifest));
  const allow = path.join(root, "ALLOW.txt");
  fs.writeFileSync(allow, ["index.html", "js/app.js", "data/summary.json", "data/fares_synthetic.json", "data/manifest.json"].join("\n"));
  return { site, allow: readAllowlist(allow), allowFile: allow };
}
const run = (fx, opts) => checkTree(fx.site, fx.allow, opts);
const refreshManifest = (fx) => {
  const m = JSON.parse(fs.readFileSync(path.join(fx.site, "data/manifest.json")));
  m.files = m.files.map((f) => ({ ...f, md5: md5(fs.readFileSync(path.join(fx.site, "data", f.file))) }));
  fs.writeFileSync(path.join(fx.site, "data/manifest.json"), JSON.stringify(m));
};

test("clean fixture passes", () => { const fx = fixture(); assert.deepEqual(run(fx).errors, []); });
test("unlisted file fails", () => { const fx = fixture(); fs.writeFileSync(path.join(fx.site, "js/extra.js"), "1"); assert.ok(run(fx).errors.some((e) => e.includes("not in public allowlist"))); });
test("allowlisted file missing fails", () => { const fx = fixture(); fs.rmSync(path.join(fx.site, "js/app.js")); assert.ok(run(fx).errors.some((e) => e.includes("allowlisted file missing"))); });
test("restricted-looking file name fails", () => { const fx = fixture(); fs.writeFileSync(path.join(fx.site, "data/fares_windows.json"), "{}"); assert.ok(run(fx).errors.some((e) => e.includes("forbidden file name"))); });
test("numeric fare-like key fails", () => {
  const fx = fixture(); const p = path.join(fx.site, "data/summary.json");
  const o = JSON.parse(fs.readFileSync(p)); o.price.median_real = 215.4; fs.writeFileSync(p, JSON.stringify(o)); refreshManifest(fx);
  assert.ok(run(fx).errors.some((e) => e.includes("fare-like key with numeric value")));
});
test("non-schematic synthetic number fails", () => {
  const fx = fixture(); const p = path.join(fx.site, "data/fares_synthetic.json");
  const o = JSON.parse(fs.readFileSync(p)); o.p1a.schematic_end = 87; fs.writeFileSync(p, JSON.stringify(o)); refreshManifest(fx);
  assert.ok(run(fx).errors.some((e) => e.includes("non-schematic numbers")));
});
test("synthetic flag removed fails", () => {
  const fx = fixture(); const p = path.join(fx.site, "data/fares_synthetic.json");
  const o = JSON.parse(fs.readFileSync(p)); delete o.synthetic; fs.writeFileSync(p, JSON.stringify(o)); refreshManifest(fx);
  assert.ok(run(fx).errors.some((e) => e.includes("not flagged synthetic")));
});
test("restricted tier marker fails", () => {
  const fx = fixture(); const p = path.join(fx.site, "data/summary.json");
  const o = JSON.parse(fs.readFileSync(p)); o.tier = "RESTRICTED"; fs.writeFileSync(p, JSON.stringify(o)); refreshManifest(fx);
  assert.ok(run(fx).errors.length > 0);
});
test("reference to private path in JS fails", () => { const fx = fixture(); fs.writeFileSync(path.join(fx.site, "js/app.js"), "fetch('../private/realfare/data/x.json')"); assert.ok(run(fx).errors.some((e) => e.includes("forbidden text"))); });
test("dollar amount in HTML fails", () => { const fx = fixture(); fs.writeFileSync(path.join(fx.site, "index.html"), "<p>Typical fare $215</p>"); assert.ok(run(fx).errors.some((e) => e.includes("forbidden text"))); });
test("md5 mismatch fails", () => { const fx = fixture(); fs.writeFileSync(path.join(fx.site, "data/summary.json"), JSON.stringify({ schema_version: "1.0.0", tier: "public" })); assert.ok(run(fx).errors.some((e) => e.includes("md5 mismatch"))); });
test("skipped Stage B cross-check fails by default", () => { const fx = fixture({ cross: "skipped" }); assert.ok(run(fx).errors.some((e) => e.includes("cross-check not passed"))); });
test("skipped cross-check passes only with explicit test flag, with warning", () => { const fx = fixture({ cross: "skipped" }); const r = run(fx, { allowTest: true }); assert.deepEqual(r.errors, []); assert.equal(r.warnings.length, 1); });
test("manifest missing fails", () => { const fx = fixture(); fs.rmSync(path.join(fx.site, "data/manifest.json")); assert.ok(run(fx).errors.length > 0); });
test("unexpected binary type fails", () => { const fx = fixture(); fs.writeFileSync(path.join(fx.site, "data/x.csv"), "a"); assert.ok(run(fx).errors.length > 0); });
test("wildcard allowlist entry is rejected", () => { const fx = fixture(); fs.appendFileSync(fx.allowFile, "\njs/*"); assert.throws(() => readAllowlist(fx.allowFile)); });
test(".DS_Store and .gitkeep tolerated in source mode only", () => {
  const fx = fixture(); fs.writeFileSync(path.join(fx.site, ".DS_Store"), "x"); fs.writeFileSync(path.join(fx.site, "data/.gitkeep"), "");
  assert.deepEqual(run(fx, { mode: "source" }).errors, []);
  assert.ok(run(fx, { mode: "dist" }).errors.length >= 2);
});
