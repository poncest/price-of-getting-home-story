// =============================================================================
// PGH · Phase 5 browser tests (Playwright + axe-core) for the addendum 2 story
// (H1 turn "Look closer" with R1; B1; M1; P1b in Limits and method), cleared fare values. Default target: the PUBLIC BUILD (dist/public)
// served by tools/serve.mjs, which refuses to start unless the fail-closed check passes.
//   node tools/build_public.mjs && node --test tests/phase5/site.test.mjs
// Env: PGH_CHROME=/path/to/chrome (optional), PGH_SCREENS=dir (save screenshots),
//      PGH_PREVIEW_DIR=dir  serve a preview tree instead (cloud review only; never a release check)
// =============================================================================
import test, { before, after } from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import http from "node:http";
import { spawn } from "node:child_process";
import { createRequire } from "node:module";
import { chromium } from "playwright";

const require = createRequire(import.meta.url);
const AXE = fs.readFileSync(require.resolve("axe-core/axe.min.js"), "utf8");
const PORT = 4185, URL0 = `http://127.0.0.1:${PORT}/`;
const PREVIEW = process.env.PGH_PREVIEW_DIR;
const ROOT = PREVIEW || "dist/public";
const WIDTHS = [375, 400, 768, 1440];
const DATA = Object.fromEntries(["summary", "access_windows", "seasonal_gap", "fares_cleared", "manifest", "seats_context", "outcomes"]
  .map((f) => [f, JSON.parse(fs.readFileSync(path.join(ROOT, `data/${f}.json`), "utf8"))]));
const SHOTS = process.env.PGH_SCREENS;

// independent expected formatting (mirrors the documented display rules, not the page code)
const pct = (x) => { const r = Math.round(x * 100); return r > 0 ? `+${r}%` : r < 0 ? `−${-r}%` : "0%"; };
const pct100 = (p) => (p > 0 ? `+${p}%` : p < 0 ? `−${-p}%` : "0%");
const pctPlain = (x) => `${Math.round(Math.abs(x) * 100)}%`;
const share = (x) => `${Math.round(x * 100)}%`;
const usd = (x) => `$${x}`;
const U = (arr, u) => arr.find((x) => x.unit === u);
const IW = U(DATA.access_windows.units, "ISLAND-WIDE");
const C = DATA.fares_cleared.values;
const C1 = U(C.c1.units, "ISLAND-WIDE"), C4 = U(C.c4.units, "ISLAND-WIDE"), C4S = U(C.c4.units, "SJU");
const C6 = U(C.c6.units, "ISLAND-WIDE"), C6S = U(C.c6.units, "SJU");
const CTX = DATA.seats_context, US = CTX.benchmark.units.find((u) => u.scope === "national"), PR = CTX.benchmark.units.find((u) => u.scope === "pr_in");
const EXPECTED_FACTS = {
  fare_iw_start: usd(C1.start_usd), fare_iw_end: usd(C1.end_usd), fare_iw_pct: pct100(C1.change_pct),
  seats_iw_signed: pct(IW.seats.change), seats_iw_pct: pctPlain(IW.seats.change),
  f_fare_pct: `${Math.abs(C1.change_pct)}%`,
  pse_months_fewer: DATA.seats_context.airport_months_fewer_seats.PSE.map((m) => ["January","February","March","April","May","June","July","August","September","October","November","December"][m - 1]).join(" and "),
  seats_iw_start_m: (IW.seats.start / 1e6).toFixed(1), seats_iw_end_m: (IW.seats.end / 1e6).toFixed(1),
  dep_iw_pct: pctPlain(IW.departures.change),
  origins_iw_start: String(IW.nonstop_origins.start), origins_iw_end: String(IW.nonstop_origins.end),
  r1_eligible: String(C6.eligible_routes), r1_lower: String(C6.routes_lower), r1_cov_start: `${C6.coverage_start_pct}%`, r1_cov_end: `${C6.coverage_end_pct}%`,
  r1_sju_lower: String(C6S.routes_lower), r1_sju_eligible: String(C6S.eligible_routes),
  us_gap_start: share(US.amp_start), us_gap_end: share(US.amp_end),
  lean_med: pct(CTX.months.lean_median_change), peak_med: pct(CTX.months.peak_median_change),
  gap_iw_start: share(DATA.summary.timing.gap_start), gap_iw_end: share(DATA.summary.timing.gap_end), gap_iw_pct: pctPlain(DATA.summary.timing.gap_change),
  gap_sju_pct: pctPlain(U(DATA.seasonal_gap.units, "SJU").change),
  mrsd_iw_start: `${C4.start_pct.toFixed(1)}%`, mrsd_iw_end: `${C4.end_pct.toFixed(1)}%`, mrsd_iw_pct: `${Math.abs(C4.change_pct)}%`,
  mrsd_sju_start: `${C4S.start_pct.toFixed(1)}%`, mrsd_sju_end: `${C4S.end_pct.toFixed(1)}%`,
};
// every dollar amount that may appear anywhere on the page: the cleared values (C1, C2) and axis ticks
const CLEARED_USD = new Set([...C.c1.units.flatMap((u) => [u.start_usd, u.end_usd]), ...C.c2.quarters.map((q) => q.usd)]);

let server, browser;
before(async () => {
  if (PREVIEW) {
    const TYPES = { ".html": "text/html", ".js": "text/javascript", ".css": "text/css", ".json": "application/json", ".woff2": "font/woff2" };
    server = http.createServer((req, res) => {
      let f = path.join(PREVIEW, decodeURIComponent(new URL(req.url, URL0).pathname));
      if (fs.existsSync(f) && fs.statSync(f).isDirectory()) f = path.join(f, "index.html");
      if (!fs.existsSync(f)) { res.writeHead(404); return res.end(); }
      res.writeHead(200, { "Content-Type": TYPES[path.extname(f)] || "application/octet-stream" }); fs.createReadStream(f).pipe(res);
    }).listen(PORT, "127.0.0.1");
  } else {
    server = spawn(process.execPath, ["tools/serve.mjs", "--port", String(PORT)], { stdio: ["ignore", "pipe", "pipe"] });
    await new Promise((res, rej) => { server.stdout.on("data", (d) => String(d).includes("http://") && res()); server.stderr.on("data", (d) => rej(new Error(String(d)))); setTimeout(() => rej(new Error("server timeout")), 8000); });
  }
  browser = await chromium.launch(process.env.PGH_CHROME ? { executablePath: process.env.PGH_CHROME } : {});
});
after(async () => { await browser?.close(); PREVIEW ? server?.close() : server?.kill(); });

async function open(width, opts = {}, pagePath = "") {
  const ctx = await browser.newContext({ viewport: { width, height: 900 }, deviceScaleFactor: width < 800 ? 2 : 1, ...opts });
  const page = await ctx.newPage();
  const errors = [], requests = [];
  page.on("console", (m) => m.type() === "error" && errors.push(m.text()));
  page.on("pageerror", (e) => errors.push(String(e)));
  page.on("request", (r) => requests.push(r.url()));
  await page.goto(URL0 + pagePath);
  await page.waitForSelector("html[data-ready=true]", { timeout: 10000 });
  await page.evaluate(() => document.fonts.ready);
  return { ctx, page, errors, requests };
}

for (const w of WIDTHS) {
  test(`layout @${w}px: loads, no console errors, no horizontal overflow, SVG text inside its chart`, async () => {
    const { ctx, page, errors, requests } = await open(w);
    assert.deepEqual(errors, []);
    const overflow = await page.evaluate(() => document.documentElement.scrollWidth - window.innerWidth);
    assert.ok(overflow <= 0, `horizontal overflow ${overflow}px`);
    const clipped = await page.evaluate(() => {
      const out = [];
      document.querySelectorAll(".chart-body svg").forEach((svg) => {
        const W = svg.viewBox.baseVal.width, H = svg.viewBox.baseVal.height;
        svg.querySelectorAll("text").forEach((t) => { const b = t.getBBox(); if (b.width && (b.x < -1 || b.x + b.width > W + 1 || b.y < -1 || b.y + b.height > H + 1)) out.push(`${svg.parentElement.id}: "${t.textContent}"`); });
      });
      return out;
    });
    assert.deepEqual(clipped, [], `clipped SVG text: ${clipped.join("; ")}`);
    assert.equal(await page.locator(".chart-body svg").count(), 5);
    assert.ok(requests.every((u) => u.startsWith(URL0)), "only same-origin requests");
    if (SHOTS) { fs.mkdirSync(SHOTS, { recursive: true }); await page.screenshot({ path: path.join(SHOTS, `pgh_p5_${w}.png`), fullPage: true }); }
    await ctx.close();
  });
}

test("structure: questions-first opening, H1-H4 chapters with outcomes, H0 verdict with three answers", async () => {
  const { ctx, page } = await open(1440);
  assert.equal(await page.locator(".answers").count(), 0, "the early three-answer summary is gone");
  assert.equal(await page.locator(".oneline").count(), 0, "one-line finding replaced (addendum 3 K1)");
  assert.equal(await page.locator(".findings-list li").count(), 4);
  const findings = await page.locator(".findings").innerText();
  assert.ok(!/\b58\b|\b59\b/.test(findings), "the same-route count stays out of the findings (K2)");
  assert.ok(findings.includes("All three airports shared in the gains on price and seats"));
  // copy lock: one methodological position on both pages (the preregistration is not fully data-blind)
  const body = await page.locator("body").innerText();
  assert.ok(!/before (any|the) results? (was|were) seen/i.test(body), "no 'before the results were seen' claim");
  assert.ok(/before the two periods were compared/.test(body) && /data-quality review had already been seen/.test(body));
  assert.ok(PR.seats_change > 2 * US.seats_change, "finding 02: 'more than twice the growth rate' holds");
  assert.equal(await page.locator('header a[href="https://orcid.org/0000-0003-4457-1633"]').count(), 1);
  assert.equal(await page.locator('header a[href="evidence/"]').count(), 1);
  assert.equal(await page.locator(".agenda-list li").count(), 4);
  for (const h of ["h1", "h2", "h3", "h4"]) {
    assert.equal(await page.locator(`#${h} .badge`).count(), 1, `${h} outcome badge`);
    assert.equal(await page.locator(`#${h} .big`).count() >= 1, true, `${h} headline number`);
  }
  assert.deepEqual(await page.$$eval("#h1 .badge, #h2 .badge, #h3 .badge, #h4 .badge", (b) => b.map((x) => x.textContent)), ["Not supported", "Not supported", "Supported", "Not supported"]);
  assert.equal(await page.locator("#verdict .verdict-list li").count(), 3);
  assert.equal(await page.locator(".synthetic-tag, .draft-flag").count(), 0);
  // addendum 2: the turn is inside H1; H3 has no turn styling; P1b sits in Limits and method
  assert.equal(await page.locator("#h1 .closer #r1").count(), 1, "R1 inside the H1 Look closer block");
  assert.equal(await page.locator(".turn, .turn-key, #p2b, #p3a").count(), 0);
  assert.equal(await page.locator("#p1b, .limits").count(), 0, "P1b and Limits moved to the Evidence page");
  assert.equal((await page.locator("#verdict .section-key").innerText()).trim().toUpperCase(), "BOTTOM LINE · H0");
  assert.equal(await page.locator("#verdict .verdict-h0").count(), 1);
  assert.equal(await page.locator(".cannot-list dt").count(), 6);
  assert.equal(await page.locator(".pubfoot a").count(), 5);
  assert.deepEqual(await page.$$eval("figure .supp", (e) => e.map((x) => x.closest("figure").querySelector(".chart-body").id)), ["r1", "b1", "m1"], "supplementary label on R1, B1, M1");
  const vans = await page.$$eval("#verdict .vans", (e) => e.map((x) => x.textContent.trim()));
  assert.equal(vans[2], "No clear evidence of greater difficulty");
  assert.ok(!(await page.locator("body").innerText()).includes("Harder, on this measure"));
  const size = (sel) => page.$eval(sel, (e) => parseFloat(getComputedStyle(e).fontSize));
  assert.ok((await size("#h1-q")) > (await size("#h3-q")), "H1 heading larger than H3 (Fukinsei)");
  assert.ok((await size("#h3-q")) >= (await size("#h4-q")), "H4 no larger than H3 (compact)");
  // the formal outcomes stay visible in the verdict
  const formal = await page.$$eval("#verdict .vformal", (e) => e.map((x) => x.textContent));
  // formal lines agree with outcomes.json (labels only)
  const O = (h, d, u) => DATA.outcomes.outcomes.find((o) => o.hypothesis === h && o.dimension === d && o.unit === u).outcome;
  assert.equal(O("H0", "price", "ISLAND-WIDE"), "Limited support"); for (const u of ["SJU", "BQN", "PSE"]) assert.equal(O("H0", "price", u), "Supported");
  for (const u of ["ISLAND-WIDE", "SJU", "BQN", "PSE"]) { assert.equal(O("H0", "access", u), "Supported"); assert.equal(O("H0", "seasonality", u), "Not supported"); }
  assert.equal(O("H3", "seasonality", "ISLAND-WIDE"), "Supported"); assert.equal(O("H3", "seasonality", "SJU"), "Supported");
  assert.equal(O("H3", "seasonality", "BQN"), "Limited support"); assert.equal(O("H3", "seasonality", "PSE"), "Limited support");
  assert.ok(formal[0].includes("price: supported at each airport; limited support island-wide"), formal[0]);
  assert.ok(formal[1].includes("access: supported, island-wide and at each airport"), formal[1]);
  assert.ok(formal[2].includes("timing: not supported, island-wide and at each airport") && formal[2].includes("H3: supported island-wide and at San Juan; limited support at Aguadilla and Ponce"), formal[2]);
  // the persistence qualification is shown
  assert.ok((await page.locator("#h3 .qual").innerText()).includes("2024–25"));
  await ctx.close();
});

test("fidelity: every number in running text equals the contract", async () => {
  const { ctx, page } = await open(1440);
  const facts = await page.$$eval("[data-fact]", (els) => els.map((e) => [e.dataset.fact, e.textContent]));
  assert.equal(facts.length, 31);
  for (const [k, v] of facts) assert.equal(v, EXPECTED_FACTS[k], `fact ${k}`);
  await ctx.close();
});

test("fidelity: P1a values equal the cleared tier; R1, B1, M1 and P4 labels equal the contract", async () => {
  const { ctx, page } = await open(1440);
  const usdLabels = await page.$$eval("#p1a text[data-usd]", (els) => els.map((e) => [Number(e.dataset.usd), e.textContent]));
  assert.deepEqual(usdLabels.map((d) => d[0]).sort(), C.c1.units.flatMap((u) => [u.start_usd, u.end_usd]).sort());
  for (const [v, t] of usdLabels) assert.equal(t, usd(v));
  const pcts = await page.$$eval("#p1a text[data-pct]", (els) => els.map((e) => [Number(e.dataset.pct), e.textContent]));
  assert.deepEqual(pcts.map((d) => d[0]).sort(), C.c1.units.map((u) => u.change_pct).sort());
  for (const [v, t] of pcts) assert.equal(t, pct100(v));
  // R1: squares and counts equal C6 (counts only)
  assert.equal(await page.locator("#r1 .r1-lower").count(), C6.routes_lower);
  assert.equal(await page.locator("#r1 .r1-higher").count(), C6.routes_higher);
  assert.equal(await page.locator("#r1 .r1-unit").count(), C6.eligible_routes);
  assert.deepEqual(await page.$$eval("#r1 text[data-count]", (e) => e.map((x) => Number(x.dataset.count))), [C6.routes_lower, C6.routes_higher]);
  // B1: two bars, values equal the context file; the PR window seats equal the frozen access windows
  const b1 = await page.$$eval("#b1 text[data-value]", (els) => els.map((e) => [Number(e.dataset.value), e.textContent]));
  assert.deepEqual(b1.map((d) => d[0]), [PR.seats_change, US.seats_change]);
  for (const [v, t] of b1) assert.equal(t, pct(v));
  assert.equal(PR.seats_start, IW.seats.start); assert.equal(PR.seats_end, IW.seats.end);
  assert.equal(await page.locator("#b1 .b1-benchmark").count(), 1, "benchmark drawn as an outline");
  // H3 headline (summary) and the DX3 Puerto Rico amplitude describe the same measure
  assert.equal(share(DATA.summary.timing.gap_start), share(PR.amp_start)); assert.equal(share(DATA.summary.timing.gap_end), share(PR.amp_end));
  // M1: 12 month labels equal the contract
  const m1 = await page.$$eval("#m1 text[data-value]", (els) => els.map((e) => [Number(e.dataset.value), e.textContent]));
  assert.equal(m1.length, 12);
  m1.forEach(([v, t], i) => { assert.equal(v, CTX.months.months[i].seats_change); assert.equal(t, pct(v)); });
  assert.ok(CTX.months.months.every((m) => m.seats_change > 0) === CTX.months.every_month_gained);
  const p4 = await page.$$eval("#p4 text[data-value]", (els) => els.map((e) => [Number(e.dataset.value), e.textContent]));
  for (const [v, t] of p4) assert.equal(t, pct(v));
  const sentences = await page.$$eval(".airport-notes p", (ps) => ps.map((p) => p.textContent));
  assert.ok(sentences[0].includes(`${C4S.start_pct.toFixed(1)}% to ${C4S.end_pct.toFixed(1)}%`), sentences[0]);
  assert.ok(sentences[2].includes("unchanged at 2 (the count, not necessarily the same airports)"));
  const lostPSE = CTX.airport_months_fewer_seats.PSE;
  if (lostPSE.length) assert.ok(sentences[2].includes("fewer scheduled seats than in 2010–12"), sentences[2]);
  await ctx.close();
});

test("fidelity (evidence page): P1b data table lists every cleared quarter and nothing else", async () => {
  const { ctx, page } = await open(1440, {}, "evidence/");
  const rows = await page.$$eval("#p1b-data tbody tr", (r) => r.map((x) => [...x.children].map((c) => c.textContent)));
  assert.equal(rows.length, C.c2.quarters.length);
  C.c2.quarters.forEach((q, i) => { assert.equal(rows[i][0], q.period_q); assert.equal(rows[i][1], usd(q.usd)); });
  await ctx.close();
});

test("interaction: keyboard focus opens tooltips, Escape closes, arrows step M1 months", async () => {
  const { ctx, page } = await open(1440);
  await page.locator("#p4 .hit").first().focus();
  assert.equal(await page.locator("#p4 .tooltip").isVisible(), true);
  await page.keyboard.press("Escape");
  assert.equal(await page.locator("#p4 .tooltip").isHidden(), true);
  await page.locator("#m1 .hit").focus();
  let t;
  t = await page.locator("#m1 .tooltip").textContent();
  assert.ok(t.startsWith("September"), t);
  await page.keyboard.press("ArrowRight");
  t = await page.locator("#m1 .tooltip").textContent();
  assert.ok(t.startsWith("October"), t);
  await ctx.close();
});

test("interaction: touch tap opens a tooltip, tapping outside closes it; targets at least 44px (375px)", async () => {
  const { ctx, page } = await open(375, { hasTouch: true, isMobile: true });
  const hit = page.locator("#p1a .hit").nth(1);
  await hit.scrollIntoViewIfNeeded();
  await hit.tap();
  assert.equal(await page.locator("#p1a .tooltip").isVisible(), true);
  await page.locator("h1").tap();
  assert.equal(await page.locator("#p1a .tooltip").isHidden(), true);
  const sizes = await page.$$eval(".hit", (els) => els.map((e) => { const r = e.getBoundingClientRect(); return Math.min(r.width, r.height); }));
  assert.ok(sizes.every((s) => s >= 44), `touch targets below 44px: ${sizes.filter((s) => s < 44).length}`);
  await ctx.close();
});

for (const w of [375, 1440]) {
  test(`accessibility @${w}px: axe-core WCAG 2.x A/AA, no serious or critical violations`, async () => {
    const { ctx, page } = await open(w);
    await page.$$eval("details.data", (ds) => ds.forEach((d) => (d.open = true)));
    await page.addScriptTag({ content: AXE });
    const r = await page.evaluate(() => axe.run(document, { runOnly: { type: "tag", values: ["wcag2a", "wcag2aa", "wcag21a", "wcag21aa", "wcag22aa"] } }));
    const bad = r.violations.filter((v) => ["serious", "critical"].includes(v.impact));
    assert.deepEqual(bad.map((v) => `${v.id}: ${v.nodes.length}`), []);
    await ctx.close();
  });
}

test("accessibility: every chart has a heading, an accessible SVG name and a data table", async () => {
  const { ctx, page } = await open(1440);
  const figs = await page.$$eval("figure.chart", (fs) => fs.map((f) => ({ title: !!f.querySelector(".chart-title"), name: f.querySelector("svg")?.getAttribute("aria-label")?.length > 20, table: !!f.querySelector("details.data table") })));
  assert.equal(figs.length, 5);
  assert.ok(figs.every((f) => f.title && f.name && f.table), JSON.stringify(figs));
  await page.$$eval("details.data", (ds) => ds.forEach((d) => (d.open = true)));
  assert.equal(await page.locator("table td:empty").count(), 0, "no empty data cells");
  await ctx.close();
});

test("disclosure: every dollar amount on the page (text, tables, tooltips, labels) is a cleared value or an axis tick; no restricted requests", async () => {
  const { ctx, page, requests } = await open(1440);
  await page.$$eval("details.data", (ds) => ds.forEach((d) => (d.open = true)));
  // collect tooltip texts for every hit target as well
  const tips = [];
  for (const id of ["p1a", "b1", "p4"]) {
    const n = await page.locator(`#${id} .hit`).count();
    for (let i = 0; i < n; i++) { await page.locator(`#${id} .hit`).nth(i).focus(); tips.push(await page.locator(`#${id} .tooltip`).innerText()); }
  }
  const text = (await page.evaluate(() => document.body.innerText)) + "\n" + tips.join("\n");
  const ticks = [];
  const amounts = [...text.matchAll(/\$\s?([\d,]+)/g)].map((m) => Number(m[1].replace(/,/g, "")));
  const bad = amounts.filter((a) => !CLEARED_USD.has(a) && !ticks.includes(a));
  assert.deepEqual(bad, [], `uncleared dollar amounts: ${bad.join(", ")}`);

  // BQN and PSE fare seasonality: direction only, never a value
  assert.ok(!/Aguadilla[^.]*\d\.\d%/.test(text) && !/Ponce[^.]*\d\.\d%/.test(text), "fare seasonality value shown for a smaller airport");
  assert.ok(requests.every((u) => !/private|restricted|realfare|fares_windows|fares_quarterly/i.test(u)));
  // C6: the same-route block shows counts and coverage only. Every percentage in it is a coverage value.
  const closer = await page.locator("#h1 .closer").innerText();
  // the survey's "10% ticket sample" in the caption is a source description, not a statistic
  const pcts = [...closer.matchAll(/(\d+)%(?! ticket sample)/g)].map((m) => Number(m[1]));
  const allowedPct = new Set(C.c6.units.flatMap((u) => [u.coverage_start_pct, u.coverage_end_pct]));
  assert.deepEqual(pcts.filter((p) => !allowedPct.has(p)), [], "percentage other than C6 coverage in the same-route block");
  assert.ok(!/Aguadilla[^.]*\d+ of \d+ routes|Ponce[^.]*\d+ of \d+ routes/.test(text), "C6 counts for BQN or PSE (not cleared)");
  assert.equal(DATA.fares_cleared.values.c6.units.map((u) => u.unit).join(","), "ISLAND-WIDE,SJU");
  assert.equal(DATA.manifest.fare_mode, "cleared");
  assert.equal(DATA.manifest.stage_b_crosscheck, "passed");
  await ctx.close();
});

// ---------------- Evidence and methods page (addendum 3) ----------------
for (const w of WIDTHS) {
  test(`evidence page @${w}px: loads, no console errors, no horizontal overflow, SVG text inside its chart`, async () => {
    const { ctx, page, errors, requests } = await open(w, {}, "evidence/");
    assert.deepEqual(errors, []);
    const overflow = await page.evaluate(() => document.documentElement.scrollWidth - window.innerWidth);
    assert.ok(overflow <= 0, `horizontal overflow ${overflow}px`);
    assert.equal(await page.locator(".chart-body svg").count(), 1);
    assert.ok(requests.every((u) => u.startsWith(URL0)), "only same-origin requests");
    if (SHOTS) { fs.mkdirSync(SHOTS, { recursive: true }); await page.screenshot({ path: path.join(SHOTS, `pgh_evidence_${w}.png`), fullPage: true }); }
    await ctx.close();
  });
}

test("evidence page: contents links resolve, back links, nine sections, citation", async () => {
  const { ctx, page } = await open(1440, {}, "evidence/");
  const hrefs = await page.$$eval(".ev-toc a", (as) => as.map((a) => a.getAttribute("href")));
  assert.equal(hrefs.length, 9);
  for (const h of hrefs) assert.equal(await page.locator(h).count(), 1, `anchor ${h}`);
  assert.deepEqual(await page.$$eval(".back a", (as) => as.map((a) => a.getAttribute("href"))), ["../", "../"]);
  assert.ok((await page.locator("#bibtex").innerText()).includes("@misc{ponce2026pgh"));
  assert.equal(await page.locator("#copy-status[aria-live=polite]").count(), 1, "copy result is announced");
  assert.equal(await page.locator("table td:empty").count(), 0, "no empty data cells");
  assert.ok(/not fully data-blind/i.test(await page.locator("#preregistration").innerText()));
  await ctx.close();
});

test("evidence page fidelity: outcomes, cut-off sensitivity, same-route and benchmark tables equal the contract", async () => {
  const { ctx, page } = await open(1440, {}, "evidence/");
  const rows = await page.$$eval("#outcomes-table tbody tr", (r) => r.map((x) => [...x.children].map((c) => c.textContent)));
  assert.equal(rows.length, 8);
  const O = DATA.outcomes.outcomes;
  const cells = rows.flatMap((r) => r.slice(1));
  assert.equal(cells.length, O.length, "every outcome label shown once, no empty cells");
  for (const r of rows) {
    const [h, rest] = r[0].split(" · ");
    const dim = /timing|seasonality|when you travel/i.test(rest) ? "seasonality" : /access|accessible/i.test(rest) ? "access" : "price";
    if (h === "H4") { assert.equal(r.length, 2); assert.ok(r[1].startsWith(O.find((o) => o.hypothesis === "H4" && o.dimension === dim).outcome + " ("), r[1]); }
    else ["ISLAND-WIDE", "SJU", "BQN", "PSE"].forEach((u, i) => assert.equal(r[i + 1], O.find((o) => o.hypothesis === h && o.dimension === dim && o.unit === u).outcome, `${h} ${dim} ${u}`));
  }
  const sens = await page.$$eval("#sens-table tbody tr", (r) => r.map((x) => [...x.children].map((c) => c.textContent)));
  DATA.outcomes.h0_cutoff_sensitivity.forEach((s, i) => { assert.equal(sens[i][1], s.final_outcome); assert.equal(sens[i][3], `${s.sets_matching_final} of ${s.sets_total}`); });
  const iw = DATA.outcomes.h0_cutoff_sensitivity.find((s) => s.unit === "ISLAND-WIDE");
  assert.deepEqual(iw.sets.filter((x) => x.provisional_outcome !== iw.final_outcome).map((x) => x.cutoffs), ["w1=5"], "the sensitivity note's explanation applies to w1=5 only");
  const c6 = await page.$$eval("#c6-table tbody tr", (r) => r.map((x) => [...x.children].map((c) => c.textContent)));
  assert.equal(c6.length, C.c6.units.length);
  C.c6.units.forEach((u, i) => assert.deepEqual(c6[i].slice(1), [String(u.eligible_routes), String(u.routes_lower), String(u.routes_higher), `${u.coverage_start_pct}%`, `${u.coverage_end_pct}%`]));
  const bench = await page.$$eval("#bench-table tbody tr", (r) => r.map((x) => [...x.children].map((c) => c.textContent)));
  assert.equal(bench[0][3], pct(PR.seats_change)); assert.equal(bench[1][3], pct(US.seats_change));
  await ctx.close();
});

test("evidence page interaction: P1b keyboard steps quarters", async () => {
  const { ctx, page } = await open(1440, {}, "evidence/");
  await page.locator("#p1b .hit").focus();
  let t = await page.locator("#p1b .tooltip").textContent();
  const last = C.c2.quarters.at(-1);
  assert.ok(t.startsWith(last.period_q) && t.includes(usd(last.usd)), t);
  await page.keyboard.press("ArrowLeft");
  t = await page.locator("#p1b .tooltip").textContent();
  assert.ok(t.startsWith(C.c2.quarters.at(-2).period_q), t);
  await ctx.close();
});

for (const w of [375, 1440]) {
  test(`evidence page accessibility @${w}px: axe-core WCAG 2.x A/AA, no serious or critical violations`, async () => {
    const { ctx, page } = await open(w, {}, "evidence/");
    await page.$$eval("details.data", (ds) => ds.forEach((d) => (d.open = true)));
    await page.addScriptTag({ content: AXE });
    const r = await page.evaluate(() => axe.run(document, { runOnly: { type: "tag", values: ["wcag2a", "wcag2aa", "wcag21a", "wcag21aa", "wcag22aa"] } }));
    const bad = r.violations.filter((v) => ["serious", "critical"].includes(v.impact));
    assert.deepEqual(bad.map((v) => `${v.id}: ${v.nodes.length}`), []);
    await ctx.close();
  });
}

test("evidence page disclosure: dollar amounts are cleared values or round axis ticks; no fixed-basket counts; no private links", async () => {
  const { ctx, page, requests } = await open(1440, {}, "evidence/");
  await page.$$eval("details.data", (ds) => ds.forEach((d) => (d.open = true)));
  const tips = [];
  await page.locator("#p1b .hit").focus();
  for (let i = 0; i < C.c2.quarters.length; i++) { tips.push(await page.locator("#p1b .tooltip").innerText()); await page.keyboard.press("ArrowLeft"); }
  const text = (await page.evaluate(() => document.body.innerText)) + "\n" + tips.join("\n");
  const ticks = await page.$$eval("#p1b svg text", (ts) => ts.map((t) => t.textContent).filter((s) => /^\$\d+$/.test(s)).map((s) => Number(s.slice(1))));
  assert.ok(ticks.every((t) => t % 50 === 0), "axis ticks are round scale values");
  const amounts = [...text.matchAll(/\$\s?([\d,]+)/g)].map((m) => Number(m[1].replace(/,/g, "")));
  assert.deepEqual(amounts.filter((a) => !CLEARED_USD.has(a) && !ticks.includes(a)), []);
  assert.ok(!/\b(links?|link changes?)\b[^.]*\d+ (up|down|positive|negative)/i.test(text), "fixed-basket link counts (C5 not cleared)");
  assert.ok(!/Aguadilla[^.]*\d\.\d%|Ponce[^.]*\d\.\d%/.test(text), "fare seasonality value for a smaller airport");
  const links = await page.$$eval("a[href]", (as) => as.map((a) => a.href));
  assert.ok(links.every((h) => !/github\.com\/poncest\/price-of-getting-home(?![-\w])/i.test(h)), "no link to the private repository"); // the public -story repo is allowed (PGH_13)
  assert.ok(links.includes("https://github.com/poncest/price-of-getting-home-story"), "Evidence links the public repository");
  assert.ok(requests.every((u) => !/private|restricted|realfare/i.test(u)));
  await ctx.close();
});
