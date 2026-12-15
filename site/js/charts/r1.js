// R1 · H1 turn ("Look closer"): the same routes in both periods, as a unit chart.
// Counts and coverage only (clearance C6, disclosure record §5b): no route names, no route-level fare,
// no passenger-weighted change. Every square has equal size by design; coverage is stated in words.
// Supplementary check (DX1). No interaction: the chart carries two counts, given in full in the text and table.
import { BREAK, mount, svgFor, dataTable } from "../ui.js";

export function renderR1(container, details, c6) {
  const iw = c6.units.find((u) => u.unit === "ISLAND-WIDE");
  mount(container, (W) => {
    const mob = W < BREAK;
    const n = iw.eligible_routes, lower = iw.routes_lower, higher = iw.routes_higher;
    const cols = mob ? 10 : 20, gap = mob ? 5 : 6, labelW = mob ? 0 : 150;
    const cell = Math.max(10, Math.min(mob ? 28 : 34, Math.floor((W - labelW - (cols - 1) * gap) / cols)));
    const rows = Math.ceil(n / cols), gridW = cols * cell + (cols - 1) * gap, gridH = rows * cell + (rows - 1) * gap;
    const H = mob ? gridH + 44 : gridH;
    const svg = svgFor(container, W, H, `Unit chart: ${n} routes flown in both periods, island-wide. ${lower} had a lower typical fare recently, ${higher} a higher fare${iw.routes_unchanged ? `, ${iw.routes_unchanged} unchanged` : ""}.`);
    const g = svg.append("g").attr("aria-hidden", "true");
    // order: lower first, then unchanged, then higher (layout only)
    const kinds = [...Array(lower).fill("lower"), ...Array(iw.routes_unchanged).fill("same"), ...Array(higher).fill("higher")];
    kinds.forEach((k, i) => {
      const x = (i % cols) * (cell + gap), y = Math.floor(i / cols) * (cell + gap);
      if (k === "lower") g.append("rect").attr("x", x).attr("y", y).attr("width", cell).attr("height", cell).attr("fill", "var(--primary)").attr("class", "r1-unit r1-lower");
      else g.append("rect").attr("x", x + 0.75).attr("y", y + 0.75).attr("width", cell - 1.5).attr("height", cell - 1.5).attr("fill", "none")
        .attr("stroke", "var(--hist-mark)").attr("stroke-width", 1.5).attr("class", `r1-unit r1-${k}`);
    });
    const lx = mob ? 0 : gridW + 22, ly = mob ? gridH + 30 : gridH / 2 - 4;
    g.append("text").attr("x", lx).attr("y", ly).attr("class", "t-primary t-bold").attr("font-size", mob ? 20 : 24).attr("data-count", lower).text(`${lower} lower`);
    g.append("text").attr("x", lx + (mob ? 104 : 0)).attr("y", ly + (mob ? 0 : 28)).attr("class", "t-muted").attr("font-size", mob ? 15 : 16).attr("data-count", higher).text(`${higher} higher`);
  });
  dataTable(details, {
    caption: "Routes flown in both periods (supplementary check): counts, and their share of all sampled passengers flying from the mainland to Puerto Rico in each window. Windows 2010–12 and mid-2022 to mid-2025.",
    head: ["Unit", "Routes compared", "Lower recently", "Higher recently", "Passengers covered, 2010–12", "Passengers covered, recent"],
    rows: c6.units.map((u) => [u.label, String(u.eligible_routes), String(u.routes_lower), String(u.routes_higher), `${u.coverage_start_pct}%`, `${u.coverage_end_pct}%`]),
  });
}
