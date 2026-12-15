// PGH · accessibility audit (PGH_12): table semantics, reflow at 320/375/1440, scroll regions, heading order,
// landmarks, skip links, contents navigation, chart names and keyboard paths, BibTeX copy and announcement.
// Usage: node tests/phase5/a11y_audit.mjs   (serves dist/public; PGH_A11Y_ROOT=site for the source tree)
import http from "node:http"; import fs from "node:fs"; import path from "node:path";
import { chromium } from "playwright";
const ROOT = process.env.PGH_A11Y_ROOT || "dist/public", PORT = 4191, U = `http://127.0.0.1:${PORT}/`;
const T = { ".html": "text/html", ".js": "text/javascript", ".css": "text/css", ".json": "application/json", ".woff2": "font/woff2" };
const srv = http.createServer((q, r) => { let f = path.join(ROOT, decodeURIComponent(new URL(q.url, U).pathname)); if (fs.existsSync(f) && fs.statSync(f).isDirectory()) f = path.join(f, "index.html"); if (!fs.existsSync(f)) { r.writeHead(404); return r.end(); } r.writeHead(200, { "Content-Type": T[path.extname(f)] || "application/octet-stream" }); fs.createReadStream(f).pipe(r); }).listen(PORT);
const b = await chromium.launch(process.env.PGH_CHROME ? { executablePath: process.env.PGH_CHROME } : {});
const out = {};
for (const [name, p] of [["story", ""], ["evidence", "evidence/"]]) {
  for (const w of [320, 375, 1440]) {
    const ctx = await b.newContext({ viewport: { width: w, height: 900 } , permissions: ["clipboard-read", "clipboard-write"]});
    const pg = await ctx.newPage(); await pg.goto(U + p); await pg.waitForSelector("html[data-ready=true]"); await pg.evaluate(() => document.fonts.ready);
    await pg.$$eval("details.data", (ds) => ds.forEach((d) => (d.open = true)));
    const r = await pg.evaluate(() => {
      const res = {};
      res.overflow = document.documentElement.scrollWidth - innerWidth;
      // headings order
      const hs = [...document.querySelectorAll("h1,h2,h3,h4")].map((h) => +h.tagName[1]);
      res.headingSkips = hs.filter((l, i) => i && l > hs[i - 1] + 1).length; res.h1 = hs.filter((x) => x === 1).length;
      // landmarks
      res.landmarks = { main: document.querySelectorAll("main").length, nav: [...document.querySelectorAll("nav")].map((n) => n.getAttribute("aria-labelledby") || n.getAttribute("aria-label")), footer: document.querySelectorAll("footer").length };
      // skip link target
      const sk = document.querySelector(".skip-link"); res.skipTarget = sk ? !!document.querySelector(sk.getAttribute("href")) : null;
      // tables
      res.tables = [...document.querySelectorAll("table")].map((t) => ({ caption: !!t.querySelector("caption")?.textContent.trim(), thead: !!t.tHead, colScope: [...t.querySelectorAll("thead th")].every((h) => h.scope === "col"), rowScope: [...t.querySelectorAll("tbody tr")].every((tr) => tr.firstElementChild.tagName === "TH" && tr.firstElementChild.scope === "row"), emptyCells: [...t.querySelectorAll("td")].filter((c) => !c.textContent.trim()).length }));
      // scroll regions: those that actually overflow must be focusable and named
      res.scrollRegions = [...document.querySelectorAll(".table-wrap, pre")].filter((e) => e.scrollWidth > e.clientWidth + 1).map((e) => ({ id: e.id || e.closest("[id]")?.id, focusable: e.tabIndex >= 0, named: !!(e.getAttribute("aria-label") || e.getAttribute("aria-labelledby")), role: e.getAttribute("role") }));
      // svg text using marks-only grey, or small text below 11px
      res.svgTextHistMark = [...document.querySelectorAll("svg text")].filter((t) => getComputedStyle(t).fill.replace(/\s/g, "") === "rgb(120,132,127)").length;
      res.svgSmallText = [...document.querySelectorAll("svg text")].filter((t) => parseFloat(getComputedStyle(t).fontSize) < 10.5).map((t) => t.textContent).slice(0, 5);
      // charts: names and keyboard
      res.charts = [...document.querySelectorAll(".chart-body")].map((c) => ({ id: c.id, svgName: (c.querySelector("svg")?.getAttribute("aria-label") || "").length, hits: c.querySelectorAll(".hit").length, table: !!c.closest("figure")?.querySelector("details.data table") }));
      // focusables without accessible name
      res.unnamedFocusable = [...document.querySelectorAll("a,button,[tabindex='0']")].filter((e) => !(e.getAttribute("aria-label") || e.textContent.trim() || e.getAttribute("aria-labelledby"))).length;
      // smallest HTML text size
      res.minFont = Math.min(...[...document.querySelectorAll("p,li,dd,dt,td,th,caption,figcaption,span,a")].filter((e) => e.offsetParent && e.textContent.trim()).map((e) => parseFloat(getComputedStyle(e).fontSize)));
      // links/buttons target size
      res.smallTargets = [...document.querySelectorAll(".ev-toc a,.back a,.copy-btn,.pubfoot a,details.data summary,header a")].filter((e) => { const r = e.getBoundingClientRect(); return r.height < 24 || r.width < 24; }).map((e) => e.textContent.trim().slice(0, 30));
      return res;
    });
    // BibTeX copy and keyboard
    if (name === "evidence") {
      const btn = pg.locator(".copy-btn"); await btn.focus(); await pg.keyboard.press("Enter"); await pg.waitForTimeout(150);
      r.copied = (await pg.evaluate(() => navigator.clipboard.readText())).startsWith("@misc{ponce2026pgh");
      r.copyLive = await pg.evaluate(() => !!document.querySelector("[aria-live]"));
      // toc keyboard: focus first toc link, Enter, check scroll position / target in view
      await pg.locator(".ev-toc a").nth(2).focus(); await pg.keyboard.press("Enter"); await pg.waitForTimeout(150);
      r.tocJump = await pg.evaluate(() => { const t = document.querySelector("#outcomes").getBoundingClientRect().top; return location.hash === "#outcomes" && t >= -2 && t < 120; });
      // P1b chart keyboard path
      await pg.locator("#p1b .hit").focus(); r.p1bTip = (await pg.locator("#p1b .tooltip").isVisible());
      r.p1bLabel = (await pg.locator("#p1b .hit").getAttribute("aria-label") || "").slice(0, 90);
    }
    out[`${name}@${w}`] = r; await ctx.close();
  }
}
console.log(JSON.stringify(out, null, 1)); await b.close(); srv.close();
