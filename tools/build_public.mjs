#!/usr/bin/env node
// =============================================================================
// PGH · Phase 4 — public build (allowlist copy + fail-closed check)
// Copies ONLY the files named in tools/PUBLIC_ALLOWLIST.txt from site/ into a
// staging folder, checks the staging folder, and only then replaces dist/public.
// Refuses test data (Stage B cross-check skipped). Phase 5: also refuses the synthetic
// fare mode and any cleared fare file not produced by R/17_phase5_export_cleared.R
// (preview files from tools/fares_cleared.mjs --write-preview never reach dist/public).
// dist/public is the only folder that may ever be shared or deployed (not authorized).
//   node tools/build_public.mjs
// =============================================================================
import fs from "node:fs";
import path from "node:path";
import { readAllowlist, checkTree, checkDistMatchesSource } from "./check_public.mjs";

const SITE = "site", ALLOW = "tools/PUBLIC_ALLOWLIST.txt", OUT = "dist/public", STAGE = "dist/.staging";
function fail(msg) { console.error(`BUILD REFUSED: ${msg}`); fs.rmSync(STAGE, { recursive: true, force: true }); process.exit(1); }

const allow = readAllowlist(ALLOW);
const src = checkTree(SITE, allow, { allowTest: false, mode: "source", requireCleared: true });
if (src.errors.length) fail(`source check failed:\n  ${src.errors.join("\n  ")}`);

fs.rmSync(STAGE, { recursive: true, force: true });
for (const rel of allow) {
  const from = path.join(SITE, rel), to = path.join(STAGE, rel);
  fs.mkdirSync(path.dirname(to), { recursive: true });
  fs.copyFileSync(from, to);
}
const dist = checkTree(STAGE, allow, { allowTest: false, mode: "dist", requireCleared: true });
const same = checkDistMatchesSource(SITE, STAGE, allow);
if (dist.errors.length || same.length) fail(`staging check failed:\n  ${[...dist.errors, ...same].join("\n  ")}`);

fs.rmSync(OUT, { recursive: true, force: true });
fs.renameSync(STAGE, OUT);
fs.writeFileSync("dist/build_report.json", JSON.stringify({ built_at: new Date().toISOString(), files: [...allow], check: "passed" }, null, 2));
console.log(`PUBLIC BUILD OK: ${allow.size} files -> ${OUT} (local only; sharing/deployment not authorized)`);
