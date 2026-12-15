// PGH · Evidence and methods page (addendum 3). Loads the public contract and renders tables and the
// full quarterly fare record (P1b). "R computes, D3 draws": every label and number comes from the data
// files; this file only formats and places them.
import { closeOnOutsideTap } from "./ui.js";
import { money, pctSigned, int, share } from "./format.js";
import { renderP1b } from "./charts/fares.js";

const load = (f) => fetch(`../data/${f}`, { cache: "no-cache" }).then((r) => { if (!r.ok) throw new Error(`${f}: ${r.status}`); return r.json(); });
const UNITS = ["ISLAND-WIDE", "SJU", "BQN", "PSE"];
const UNIT_LABEL = { "ISLAND-WIDE": "Island-wide", SJU: "San Juan (SJU)", BQN: "Aguadilla (BQN)", PSE: "Ponce (PSE)" };
const HYP = [
  { h: "H1", dim: "price", q: "Has flying home become more expensive?" },
  { h: "H2", dim: "access", q: "Has it become less accessible?" },
  { h: "H3", dim: "seasonality", q: "Does getting home increasingly depend on when you travel?" },
  { h: "H4", dim: "price", q: "Do island-wide gains hide losses at individual airports? (price)" },
  { h: "H4", dim: "access", q: "Do island-wide gains hide losses at individual airports? (access)" },
  { h: "H0", dim: "price", q: "Getting home has not become materially harder: price" },
  { h: "H0", dim: "access", q: "Getting home has not become materially harder: access" },
  { h: "H0", dim: "seasonality", q: "Getting home has not become materially harder: timing" },
];

function table(host, { caption, captionId, head, rows, rowHeader = true }) {
  const t = document.createElement("table");
  const c = document.createElement("caption"); c.textContent = caption; if (captionId) c.id = captionId; t.appendChild(c);
  const tr = t.createTHead().insertRow();
  head.forEach((h) => { const th = document.createElement("th"); th.scope = "col"; th.textContent = h; tr.appendChild(th); });
  const tb = t.createTBody();
  rows.forEach((r) => { const row = tb.insertRow(); r.forEach((v, i) => {
    const cell = document.createElement(i === 0 && rowHeader ? "th" : "td"); if (i === 0 && rowHeader) cell.scope = "row";
    const text = typeof v === "object" ? v.text : v; if (typeof v === "object" && v.colSpan) cell.colSpan = v.colSpan;
    cell.textContent = text; if (i > 0) cell.dataset.label = text; row.appendChild(cell); }); });
  host.innerHTML = ""; host.appendChild(t);
}

async function main() {
  const [outcomes, cleared, context, manifest] = await Promise.all(["outcomes.json", "fares_cleared.json", "seats_context.json", "manifest.json"].map(load));
  if (manifest.fare_mode !== "cleared" || cleared.decision_id !== manifest.fare_disclosure?.decision_id) throw new Error("public build requires the cleared fare tier");

  // 3 · formal outcomes (labels only)
  const find = (h, dim, u) => outcomes.outcomes.find((o) => o.hypothesis === h && o.dimension === dim && o.unit === u);
  table(document.getElementById("outcomes-table"), {
    caption: "Preregistered outcomes by unit (labels only). H4 compares the airports with the island-wide result, so it has one outcome per dimension, spanning the unit columns.",
    captionId: "outcomes-cap",
    head: ["Question", ...UNITS.map((u) => UNIT_LABEL[u])],
    rows: HYP.map(({ h, dim, q }) => h === "H4"
      ? [`${h} · ${q}`, { text: `${find(h, dim, "airports vs island-wide").outcome} (the three airports compared with island-wide)`, colSpan: 4 }]
      : [`${h} · ${q}`, ...UNITS.map((u) => find(h, dim, u).outcome)]),
  });
  document.getElementById("h0-note").textContent = outcomes.h0_note;

  // 4 · supplementary: same routes (C6: counts and coverage only; island-wide and SJU)
  table(document.getElementById("c6-table"), {
    caption: "Routes flown in both fare windows (2010 Q1–2012 Q4 and 2022 Q3–2025 Q2): counts, and their share of all sampled passengers flying from the mainland to Puerto Rico in each window. No route-level values.",
    head: ["Unit", "Routes compared", "Lower recently", "Higher recently", "Passengers covered, 2010–12", "Passengers covered, recent"],
    rows: cleared.values.c6.units.map((u) => [u.label, String(u.eligible_routes), String(u.routes_lower), String(u.routes_higher), `${u.coverage_start_pct}%`, `${u.coverage_end_pct}%`]),
  });
  // 4 · supplementary: US domestic benchmark (public T-100)
  table(document.getElementById("bench-table"), {
    caption: "Median of each three-year window, 2010–12 and 2023–25. Seasonal gap: busiest minus leanest month as a share of the average month. Changes are computed before rounding.",
    head: ["Scope", "Seats a year, 2010–12", "Seats a year, 2023–25", "Change", "Seasonal gap, 2010–12", "Seasonal gap, 2023–25", "Relative change"],
    rows: context.benchmark.units.map((u) => [u.label, int(u.seats_start), int(u.seats_end), pctSigned(u.seats_change), share(u.amp_start), share(u.amp_end), pctSigned(u.amp_change)]),
  });

  // 5 · robustness: H0-price cut-off sensitivity (labels and counts of cut-off sets only)
  const S = outcomes.h0_cutoff_sensitivity;
  table(document.getElementById("sens-table"), {
    caption: "H0 price outcome recomputed under each of the nine preregistered cut-off sets.",
    head: ["Unit", "Final outcome", "Cut-off sensitive", "Cut-off sets giving the final outcome"],
    rows: S.map((s) => [UNIT_LABEL[s.unit], s.final_outcome, s.cutoff_sensitive ? "Yes" : "No", `${s.sets_matching_final} of ${s.sets_total}`]),
  });
  const iw = S.find((s) => s.unit === "ISLAND-WIDE");
  const odd = iw.sets.filter((x) => x.provisional_outcome !== iw.final_outcome);
  document.getElementById("sens-note").textContent =
    `Island-wide, the outcome is ${iw.final_outcome.toLowerCase()} under ${iw.sets_matching_final} of ${iw.sets_total} cut-off sets` +
    (odd.length ? `; under ${odd.map((x) => x.cutoffs).join(", ")} it is ${odd.map((x) => x.provisional_outcome.toLowerCase()).join(", ")}, because too few route comparisons remain for the fixed-route rule to apply.` : ".") +
    " The rules never raise an outcome on a sensitive result, so the final outcome stays as shown. The island-wide limitation rests on directional evidence from a subset of routes.";

  // 6 · full quarterly record (C2)
  const t = (pq) => Number(pq.slice(0, 4)) + (Number(pq.slice(5)) - 1) / 4 + 0.125;
  renderP1b(document.getElementById("p1b"), document.getElementById("p1b-data"), {
    schematic: false, money, windows: { start: "2010–12", end: "mid-2022 to mid-2025" },
    points: cleared.values.c2.quarters.map((q) => ({ t: t(q.period_q), v: q.usd, label: q.period_q })),
  });

  // 9 · copy BibTeX
  document.querySelectorAll("[data-copy]").forEach((b) => b.addEventListener("click", async () => {
    const txt = document.getElementById(b.dataset.copy).textContent;
    const status = document.getElementById("copy-status");
    try { await navigator.clipboard.writeText(txt); status.textContent = "BibTeX copied to the clipboard."; }
    catch { status.textContent = "Copying is not available here; select the citation text to copy it."; }
    setTimeout(() => (status.textContent = ""), 4000);
  }));
  closeOnOutsideTap();
  document.documentElement.dataset.ready = "true";
}

main().catch((e) => {
  console.error(e);
  const m = document.getElementById("load-error");
  if (m) { m.hidden = false; m.textContent = "The tables could not be loaded. Serve this folder over http (see README) rather than opening the file directly."; }
});
