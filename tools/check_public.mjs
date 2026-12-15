#!/usr/bin/env node
// =============================================================================
// PGH · Phase 4 — fail-closed public disclosure check
// Nothing may be shared or deployed unless this exits 0 on the build output.
// Any unexpected file, value or state is a failure (fail closed).
//
//   node tools/check_public.mjs --source              # check site/ against the allowlist
//   node tools/check_public.mjs --dist dist/public    # check a built output
//   options: --site <dir> (default site) --allowlist <file> (default tools/PUBLIC_ALLOWLIST.txt)
//            --allow-test-data  accept stage_b_crosscheck "skipped" (test fixtures ONLY;
//                               the result is then marked NOT SHAREABLE and build_public refuses it)
// Exit codes: 0 pass · 1 disclosure/integrity failure · 2 usage error
// =============================================================================
import fs from "node:fs";
import path from "node:path";
import crypto from "node:crypto";

const FARE_KEY = /(fare|median_real|mrsd|price|usd|dollar|yield|p25|p75|iqr)/i;
const FORBIDDEN_NAME = /(restricted|private|realfare|fares_windows|fares_quarterly|\.numbers$|\.csv$|\.rds$|\.parquet$)/i;
const FORBIDDEN_TEXT = [/private\//i, /realfare/i, /fares_windows/i, /fares_quarterly/i, /restricted\//i, /"tier"\s*:\s*"RESTRICTED"/i, /do_not_share/i, /\$\s?\d/];
const TEXT_EXT = new Set([".html", ".htm", ".js", ".mjs", ".css", ".json", ".svg", ".txt", ".md", ".xml", ".webmanifest"]);
const SYNTHETIC_ALLOWED_NUMBERS = new Set([110, 90, 2010, 100, 2025.47, 82]);
// Phase 5 cleared tier (decision P5-W1-20261213): the only file that may hold fare numbers.
const CLEARED_FILE = "data/fares_cleared.json";
const CLEARED_DECISION_ID = "P5-W1-20261213";
const CLEARED_GENERATOR = "R/17_phase5_export_cleared.R";
const CLEARED_KEYS = ["c1", "c2", "c4", "c6"];           // C3, C5 and DB1C are never cleared
// C6 (disclosure record §5b): DX1 same-route counts and coverage, island-wide and SJU only.
// Exactly these keys; whole numbers only; no change, ratio, band or route identifier.
const C6_UNITS = new Set(["ISLAND-WIDE", "SJU"]);
const C6_KEYS = ["unit", "label", "eligible_routes", "routes_lower", "routes_higher", "routes_unchanged", "coverage_start_pct", "coverage_end_pct"];
// Public T-100 context for B1/M1 (PGH_12): canonical generator; preview files are never shareable.
const CONTEXT_FILE = "data/seats_context.json";
const CONTEXT_GENERATOR = "R/19_phase5_export_context.R";
// Formal outcomes for the Evidence page (addendum 3 §C1.5): LABELS ONLY. The only numbers allowed are counts
// of cut-off sets; any value, change, band, median or link count fails.
const OUTCOMES_FILE = "data/outcomes.json";
const OUTCOMES_GENERATOR = "R/20_phase5_export_outcomes.R";
const OUTCOME_LABELS = new Set(["Supported", "Limited support", "Not supported", "Insufficient evidence"]);
const OUTCOMES_NUMERIC_KEYS = new Set(["sets_total", "sets_matching_final"]);
const OUTCOMES_FORBIDDEN_KEY = /(value|change|band|median|link|pct|usd|ratio|weight|n_)/i;
export function checkOutcomes(obj) {
  const errors = [];
  const walkO = (x, p = "") => {
    if (Array.isArray(x)) return x.forEach((v, i) => walkO(v, `${p}[${i}]`));
    if (!x || typeof x !== "object") return;
    for (const [k, v] of Object.entries(x)) {
      const q = `${p}/${k}`;
      if (OUTCOMES_FORBIDDEN_KEY.test(k)) errors.push(`outcomes.json: forbidden key ${q}`);
      if (typeof v === "number" && (!OUTCOMES_NUMERIC_KEYS.has(k) || !Number.isInteger(v) || v < 0 || v > 20)) errors.push(`outcomes.json: number not allowed at ${q}`);
      if ((k === "outcome" || k === "final_outcome" || k === "provisional_outcome") && !OUTCOME_LABELS.has(v)) errors.push(`outcomes.json: unknown label at ${q}`);
      walkO(v, q);
    }
  };
  walkO(obj);
  return errors;
}
const VALUE_UNITS_C4 = new Set(["ISLAND-WIDE", "SJU"]);  // C4 values; BQN and PSE direction only

export function parseArgs(argv) {
  const a = { site: "site", allowlist: "tools/PUBLIC_ALLOWLIST.txt", source: false, dist: null, allowTest: false, clearedList: "contract/fares_cleared_list.json" };
  for (let i = 0; i < argv.length; i++) {
    const k = argv[i];
    if (k === "--source") a.source = true;
    else if (k === "--dist") a.dist = argv[++i];
    else if (k === "--site") a.site = argv[++i];
    else if (k === "--allowlist") a.allowlist = argv[++i];
    else if (k === "--allow-test-data") a.allowTest = true;
    else if (k === "--cleared-list") a.clearedList = argv[++i];
    else throw new Error(`unknown argument: ${k}`);
  }
  if (!a.source && !a.dist) throw new Error("give --source and/or --dist <dir>");
  return a;
}

const md5 = (f) => crypto.createHash("md5").update(fs.readFileSync(f)).digest("hex");

export function readAllowlist(file) {
  if (!fs.existsSync(file)) throw new Error(`allowlist missing: ${file}`);
  const lines = fs.readFileSync(file, "utf8").split(/\r?\n/).map((l) => l.trim()).filter((l) => l && !l.startsWith("#"));
  for (const l of lines) {
    if (l.includes("*") || l.includes("..") || path.isAbsolute(l)) throw new Error(`allowlist entries must be explicit relative paths: ${l}`);
  }
  return new Set(lines);
}

function walk(dir, base = dir, out = []) {
  for (const e of fs.readdirSync(dir, { withFileTypes: true })) {
    const p = path.join(dir, e.name);
    if (e.isSymbolicLink()) out.push({ rel: path.relative(base, p), symlink: true });
    else if (e.isDirectory()) walk(p, base, out);
    else out.push({ rel: path.relative(base, p).split(path.sep).join("/"), symlink: false });
  }
  return out;
}

function hasNumber(x) {
  if (typeof x === "number") return true;
  if (x && typeof x === "object") return Object.values(x).some(hasNumber);
  return false;
}
function numbers(x, out = []) {
  if (typeof x === "number") out.push(x);
  else if (x && typeof x === "object") Object.values(x).forEach((v) => numbers(v, out));
  return out;
}
function fareKeysWithNumbers(obj, p = "") {
  if (!obj || typeof obj !== "object") return [];
  let hits = [];
  for (const [k, v] of Object.entries(obj)) {
    const q = `${p}/${k}`;
    if (!Array.isArray(obj) && FARE_KEY.test(k) && hasNumber(v)) hits.push(q);
    hits = hits.concat(fareKeysWithNumbers(v, q));
  }
  return hits;
}

/**
 * Cleared fare tier (Phase 5). Fail closed: fares_cleared.json must carry the owner decision ID, its
 * numbers must equal the cleared list exactly, the manifest must record the list's MD5, and the structure
 * may hold only the cleared candidates (C1; C2 island-wide; C4 values at island-wide and SJU only).
 */
export function checkCleared(root, manifest, clearedListPath, { allowPreview = false } = {}) {
  const errors = [], warnings = [];
  const p = path.join(root, CLEARED_FILE);
  if (!fs.existsSync(p)) return { errors: [`cleared mode: ${CLEARED_FILE} missing`], warnings };
  let doc;
  try { doc = JSON.parse(fs.readFileSync(p, "utf8")); } catch (e) { return { errors: [`cleared mode: ${CLEARED_FILE} invalid JSON`], warnings }; }
  if (doc.fare_mode !== "cleared") errors.push("fares_cleared.json: fare_mode is not cleared");
  if (doc.decision_id !== CLEARED_DECISION_ID) errors.push(`fares_cleared.json: decision_id missing or wrong (${doc.decision_id})`);
  const fd = manifest.fare_disclosure || {};
  if (fd.decision_id !== CLEARED_DECISION_ID) errors.push("manifest: fare_disclosure.decision_id missing or wrong");
  // numbers may appear only under `values`
  const outside = numbers({ ...doc, values: undefined, schema_version: undefined });
  if (outside.length) errors.push(`fares_cleared.json: numbers outside values: ${outside.join(", ")}`);
  const v = doc.values || {};
  for (const k of Object.keys(v)) if (!CLEARED_KEYS.includes(k)) errors.push(`fares_cleared.json: uncleared block "${k}"`);
  if (v.c2 && v.c2.unit !== "ISLAND-WIDE") errors.push("fares_cleared.json: C2 is cleared for island-wide only");
  if (v.c2 && (v.c2.quarters || []).some((q) => q.period_q > "2025Q2")) errors.push("fares_cleared.json: C2 quarter after 2025Q2 (DB1C era is not cleared)");
  for (const u of (v.c4 && v.c4.units) || []) if (!VALUE_UNITS_C4.has(u.unit) && hasNumber(u)) errors.push(`fares_cleared.json: C4 values at ${u.unit} (direction only)`);
  if (v.c6) {
    const extra = Object.keys(v.c6).filter((k) => !["windows", "check", "units"].includes(k));
    if (extra.length) errors.push(`fares_cleared.json: C6 unexpected keys ${extra.join(", ")}`);
    for (const u of v.c6.units || []) {
      if (!C6_UNITS.has(u.unit)) errors.push(`fares_cleared.json: C6 counts at ${u.unit} (not cleared)`);
      const keys = Object.keys(u);
      if (keys.length !== C6_KEYS.length || keys.some((k) => !C6_KEYS.includes(k))) errors.push(`fares_cleared.json: C6 keys at ${u.unit} are not exactly the cleared set`);
      for (const n of numbers(u)) if (!Number.isInteger(n) || n < 0) errors.push(`fares_cleared.json: C6 non-count value ${n} at ${u.unit}`);
      if (u.routes_lower + u.routes_higher + u.routes_unchanged !== u.eligible_routes) errors.push(`fares_cleared.json: C6 counts do not add up at ${u.unit}`);
      if (u.coverage_start_pct > 100 || u.coverage_end_pct > 100) errors.push(`fares_cleared.json: C6 coverage above 100 at ${u.unit}`);
    }
  }
  // exact match with the cleared list
  if (!clearedListPath || !fs.existsSync(clearedListPath)) errors.push(`cleared list missing: ${clearedListPath}`);
  else {
    const list = JSON.parse(fs.readFileSync(clearedListPath, "utf8"));
    if (list.decision_id !== CLEARED_DECISION_ID) errors.push("cleared list: decision_id wrong");
    if (md5(clearedListPath) !== fd.cleared_list_md5) errors.push("manifest: cleared_list_md5 does not match the cleared list");
    if (JSON.stringify(list.values) !== JSON.stringify(doc.values)) errors.push("fares_cleared.json values differ from the cleared list");
  }
  if (doc.generated_by !== CLEARED_GENERATOR) {
    if (allowPreview) warnings.push(`PREVIEW: fares_cleared.json not produced by ${CLEARED_GENERATOR}; NOT SHAREABLE`);
    else errors.push(`fares_cleared.json not produced by ${CLEARED_GENERATOR} (${doc.generated_by})`);
  }
  return { errors, warnings };
}

export function checkTree(root, allow, { allowTest = false, mode = "source", clearedList = "contract/fares_cleared_list.json", requireCleared = false, allowPreview = false } = {}) {
  const errors = []; const warnings = [];
  if (!fs.existsSync(root)) return { errors: [`directory missing: ${root}`], warnings };
  // Source mode tolerates OS/placeholder noise that the allowlist build never copies;
  // dist mode tolerates nothing.
  const NOISE = /(^|\/)(\.DS_Store|\.gitkeep)$/;
  const files = walk(root).filter((f) => !(mode === "source" && NOISE.test(f.rel)));
  const present = new Set(files.map((f) => f.rel));
  for (const f of files) {
    if (f.symlink) errors.push(`symlink not allowed: ${f.rel}`);
    if (!allow.has(f.rel)) errors.push(`file not in public allowlist: ${f.rel}`);
    if (FORBIDDEN_NAME.test(f.rel)) errors.push(`forbidden file name: ${f.rel}`);
  }
  for (const a of allow) if (!present.has(a)) errors.push(`allowlisted file missing: ${a}`);

  // manifest integrity
  const manPath = path.join(root, "data/manifest.json");
  let manifest = null;
  if (fs.existsSync(manPath)) {
    try { manifest = JSON.parse(fs.readFileSync(manPath, "utf8")); } catch (e) { errors.push(`manifest unreadable: ${e.message}`); }
  } else errors.push("data/manifest.json missing");
  if (manifest) {
    if (manifest.tier !== "public") errors.push(`manifest tier is not public: ${manifest.tier}`);
    if (manifest.fare_mode === "synthetic") {
      if (requireCleared) errors.push("manifest fare_mode is synthetic: the Phase 5 build requires the cleared fare tier");
      if (present.has(CLEARED_FILE)) errors.push("synthetic mode with a cleared fare file present");
    } else if (manifest.fare_mode === "cleared") {
      if (present.has("data/fares_synthetic.json")) errors.push("cleared mode: fares_synthetic.json must not be present");
      const c = checkCleared(root, manifest, clearedList, { allowPreview });
      errors.push(...c.errors); warnings.push(...c.warnings);
    } else errors.push(`manifest fare_mode is neither synthetic nor cleared: ${manifest.fare_mode}`);
    if (manifest.stage_b_crosscheck !== "passed") {
      if (allowTest && manifest.stage_b_crosscheck === "skipped") warnings.push("TEST DATA: Stage B cross-check skipped; NOT SHAREABLE");
      else errors.push(`Stage B cross-check not passed: ${manifest.stage_b_crosscheck}`);
    }
    const listed = new Set();
    for (const f of manifest.files || []) {
      listed.add(`data/${f.file}`);
      const p = path.join(root, "data", f.file);
      if (!fs.existsSync(p)) errors.push(`manifest lists missing file: ${f.file}`);
      else if (md5(p) !== f.md5) errors.push(`md5 mismatch: ${f.file}`);
    }
    for (const r of present) if (r.startsWith("data/") && r.endsWith(".json") && r !== "data/manifest.json" && !listed.has(r)) errors.push(`data file not in manifest: ${r}`);
  }

  // content scans
  for (const f of files) {
    if (f.symlink) continue;
    const p = path.join(root, f.rel); const ext = path.extname(f.rel).toLowerCase();
    if (ext === ".json") {
      let obj;
      try { obj = JSON.parse(fs.readFileSync(p, "utf8")); } catch (e) { errors.push(`invalid JSON: ${f.rel}`); continue; }
      if (obj.tier !== "public") errors.push(`JSON tier is not public: ${f.rel}`);
      if (f.rel === "data/fares_synthetic.json") {
        if (obj.synthetic !== true) errors.push("fares_synthetic.json is not flagged synthetic");
        const bad = numbers(obj).filter((n) => !SYNTHETIC_ALLOWED_NUMBERS.has(n));
        if (bad.length) errors.push(`fares_synthetic.json holds non-schematic numbers: ${bad.join(", ")}`);
      } else if (f.rel === CLEARED_FILE) {
        // validated against the cleared list in checkCleared (cleared mode only)
        if (manifest && manifest.fare_mode !== "cleared") errors.push("fares_cleared.json present outside cleared mode");
      } else {
        for (const h of fareKeysWithNumbers(obj)) errors.push(`fare-like key with numeric value in ${f.rel}: ${h}`);
        if (f.rel === OUTCOMES_FILE) {
          errors.push(...checkOutcomes(obj));
          if (obj.generated_by !== OUTCOMES_GENERATOR) {
            if (allowPreview) warnings.push(`PREVIEW: ${OUTCOMES_FILE} not produced by ${OUTCOMES_GENERATOR}; NOT SHAREABLE`);
            else errors.push(`${OUTCOMES_FILE} not produced by ${OUTCOMES_GENERATOR} (${obj.generated_by})`);
          }
        }
        if (f.rel === CONTEXT_FILE && obj.generated_by !== CONTEXT_GENERATOR) {
          if (allowPreview) warnings.push(`PREVIEW: ${CONTEXT_FILE} not produced by ${CONTEXT_GENERATOR}; NOT SHAREABLE`);
          else errors.push(`${CONTEXT_FILE} not produced by ${CONTEXT_GENERATOR} (${obj.generated_by})`);
        }
      }
    }
    if (TEXT_EXT.has(ext)) {
      const txt = fs.readFileSync(p, "utf8");
      for (const re of FORBIDDEN_TEXT) if (re.test(txt)) errors.push(`forbidden text ${re} in ${f.rel}`);
    } else if (![".woff2", ".woff", ".png", ".ico", ".jpg", ".jpeg", ".webp"].includes(ext)) {
      errors.push(`unexpected file type in public tree: ${f.rel}`);
    }
  }
  return { errors, warnings, mode };
}

export function checkDistMatchesSource(site, dist, allow) {
  const errors = [];
  for (const a of allow) {
    const s = path.join(site, a), d = path.join(dist, a);
    if (fs.existsSync(s) && fs.existsSync(d) && md5(s) !== md5(d)) errors.push(`dist differs from source: ${a}`);
  }
  return errors;
}

function main() {
  let args;
  try { args = parseArgs(process.argv.slice(2)); } catch (e) { console.error(`usage error: ${e.message}`); process.exit(2); }
  let allow;
  try { allow = readAllowlist(args.allowlist); } catch (e) { console.error(`FAIL: ${e.message}`); process.exit(1); }
  let errors = []; let warnings = [];
  const copt = { clearedList: args.clearedList, allowPreview: args.allowTest };
  if (args.source) { const r = checkTree(args.site, allow, { allowTest: args.allowTest, mode: "source", ...copt }); errors = errors.concat(r.errors.map((e) => `[source] ${e}`)); warnings = warnings.concat(r.warnings); }
  if (args.dist) {
    const r = checkTree(args.dist, allow, { allowTest: args.allowTest, mode: "dist", ...copt }); errors = errors.concat(r.errors.map((e) => `[dist] ${e}`)); warnings = warnings.concat(r.warnings);
    if (fs.existsSync(args.site)) errors = errors.concat(checkDistMatchesSource(args.site, args.dist, allow).map((e) => `[dist] ${e}`));
  }
  for (const w of warnings) console.warn(`WARNING: ${w}`);
  if (errors.length) { console.error(`PUBLIC CHECK FAILED (${errors.length}):\n  ` + errors.join("\n  ")); process.exit(1); }
  console.log(`PUBLIC CHECK PASSED${warnings.length ? " (TEST DATA — NOT SHAREABLE)" : ""}: ${allow.size} allowlisted files`);
}

if (import.meta.url === `file://${process.argv[1]}`) main();
