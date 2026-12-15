// PGH · page bootstrap. Loads the public contract (site/data) and draws the story.
// "R computes, D3 draws": numbers come from the JSON; this file only formats and places them.
// Phase 5: fares come from the cleared tier (fares_cleared.json, decision P5-W1-20261213), already rounded.
import { closeOnOutsideTap } from "./ui.js";
import { pctPlain, pctSigned, share, num, money, pctSigned100, pct1, MONTHS } from "./format.js";
import { renderP1a } from "./charts/fares.js";
import { renderR1 } from "./charts/r1.js";
import { renderB1 } from "./charts/b1.js";
import { renderM1 } from "./charts/m1.js";
import { renderP4, airportSentences } from "./charts/p4.js";

const load = (f) => fetch(`data/${f}`, { cache: "no-cache" }).then((r) => { if (!r.ok) throw new Error(`${f}: ${r.status}`); return r.json(); });
const millions = (x) => (x / 1e6).toFixed(1);
const byUnit = (arr) => Object.fromEntries(arr.map((u) => [u.unit, u]));

/** Facts bound into running text via data-fact="key". Exported for the reconciliation test. */
export function facts({ summary, access, gap, cleared, context }) {
  const A = byUnit(access.units), G = byUnit(gap.units);
  const C1 = byUnit(cleared.values.c1.units), C4 = byUnit(cleared.values.c4.units), C6 = byUnit(cleared.values.c6.units);
  const US = context.benchmark.units.find((u) => u.scope === "national");
  const iw = A["ISLAND-WIDE"];
  return {
    // H1 · price (cleared tier, rounded by R)
    fare_iw_start: money(C1["ISLAND-WIDE"].start_usd),
    fare_iw_end: money(C1["ISLAND-WIDE"].end_usd),
    fare_iw_pct: pctSigned100(C1["ISLAND-WIDE"].change_pct),
    // Opening · the story in four findings
    f_fare_pct: `${Math.abs(C1["ISLAND-WIDE"].change_pct)}%`,
    pse_months_fewer: (context.airport_months_fewer_seats.PSE || []).map((m) => MONTHS[m - 1]).join(" and "),
    // H1 · same routes (C6: counts and coverage only; supplementary check)
    r1_eligible: String(C6["ISLAND-WIDE"].eligible_routes),
    r1_lower: String(C6["ISLAND-WIDE"].routes_lower),
    r1_cov_start: `${C6["ISLAND-WIDE"].coverage_start_pct}%`,
    r1_cov_end: `${C6["ISLAND-WIDE"].coverage_end_pct}%`,
    r1_sju_lower: String(C6.SJU.routes_lower),
    r1_sju_eligible: String(C6.SJU.eligible_routes),
    // H2 · access
    seats_iw_signed: pctSigned(iw.seats.change),
    seats_iw_pct: pctPlain(iw.seats.change),
    seats_iw_start_m: millions(iw.seats.start),
    seats_iw_end_m: millions(iw.seats.end),
    dep_iw_pct: pctPlain(iw.departures.change),
    origins_iw_pct: pctPlain(iw.nonstop_origins.change),
    origins_iw_start: num(iw.nonstop_origins.start),
    origins_iw_end: num(iw.nonstop_origins.end),
    origins_pse: num(A.PSE.nonstop_origins.start),
    // H3 · timing
    gap_iw_start: share(summary.timing.gap_start),
    gap_iw_end: share(summary.timing.gap_end),
    gap_iw_pct: pctPlain(summary.timing.gap_change),
    gap_sju_pct: pctPlain(G.SJU.change),
    us_gap_start: share(US.amp_start),
    us_gap_end: share(US.amp_end),
    lean_med: pctSigned(context.months.lean_median_change),
    peak_med: pctSigned(context.months.peak_median_change),
    mrsd_iw_start: pct1(C4["ISLAND-WIDE"].start_pct),
    mrsd_iw_end: pct1(C4["ISLAND-WIDE"].end_pct),
    mrsd_iw_pct: `${Math.abs(C4["ISLAND-WIDE"].change_pct)}%`,
    mrsd_sju_start: pct1(C4.SJU.start_pct),
    mrsd_sju_end: pct1(C4.SJU.end_pct),
  };
}

async function main() {
  const [summary, access, gap, cleared, manifest, context] = await Promise.all(
    ["summary.json", "access_windows.json", "seasonal_gap.json", "fares_cleared.json", "manifest.json", "seats_context.json"].map(load));
  if (manifest.fare_mode !== "cleared" || cleared.fare_mode !== "cleared" || cleared.decision_id !== manifest.fare_disclosure?.decision_id)
    throw new Error("public build requires the cleared fare tier");

  const F = facts({ summary, access, gap, cleared, context });
  document.querySelectorAll("[data-fact]").forEach((el) => {
    const k = el.dataset.fact;
    if (!(k in F)) throw new Error(`unknown fact ${k}`);
    el.textContent = F[k];
  });

  const support = Object.fromEntries(summary.price.units.map((u) => [u, u === "ISLAND-WIDE" ? summary.price.island_wide_support : summary.price.airports_support]));
  renderP1a(document.getElementById("p1a"), document.getElementById("p1a-data"), {
    schematic: false, support, money,
    rows: cleared.values.c1.units.map((u) => ({ unit: u.unit, label: u.label, start: u.start_usd, end: u.end_usd, change: u.change_pct })),
  });
  renderR1(document.getElementById("r1"), document.getElementById("r1-data"), cleared.values.c6);
  renderB1(document.getElementById("b1"), document.getElementById("b1-data"), context.benchmark);
  renderM1(document.getElementById("m1"), document.getElementById("m1-data"), context.months);
  renderP4(document.getElementById("p4"), document.getElementById("p4-data"), access, gap);
  const S = airportSentences(access, gap, summary, cleared, context);
  ["SJU", "BQN", "PSE"].forEach((u) => { document.getElementById(`note-${u}`).textContent = S[u]; });
  closeOnOutsideTap();
  document.documentElement.dataset.ready = "true";
}

main().catch((e) => {
  console.error(e);
  const m = document.getElementById("load-error");
  if (m) { m.hidden = false; m.textContent = "The charts could not be loaded. Serve this folder over http (see README) rather than opening the file directly."; }
});
