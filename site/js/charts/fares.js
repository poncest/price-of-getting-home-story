// P1a and P1b · H1 Price. Phase 5: real cleared fare values (fares_cleared.json, decision P5-W1-20261213),
// already rounded by the R export. The renderers only scale, place and format; they compute no fare statistic
// (R8: no highest, lowest or average fare is computed or labelled). The schematic path is kept for history only.
import { BREAK, mount, svgFor, tooltip, hitTarget, dataTable } from "../ui.js";
import { shortLabel, pctSigned100 } from "../format.js";
import { UNIT_ORDER, rowLayout, drawAirportRule } from "./rows.js";

/**
 * P1a · two-window comparison. `rows` = [{unit,label,start,end,change?}] (change in whole percent),
 * `support` = {unit: label}, `money` formats whole dollars.
 */
export function renderP1a(container, details, { rows, support, schematic, money }) {
  const R = Object.fromEntries(rows.map((r) => [r.unit, r]));
  const hasChange = rows.every((r) => typeof r.change === "number");
  const tip = tooltip(container);
  mount(container, (W) => {
    const mob = W < BREAK;
    const labelW = mob ? 84 : 150, rowH = 44, gap = mob ? 74 : 56, headH = mob ? 44 : 32;
    const changeW = hasChange && !schematic ? (mob ? 46 : 70) : 0;
    const lay = rowLayout({ top: headH, rowH, gap });
    const H = lay.bottom + 36;
    const svg = svgFor(container, W, H, schematic
      ? "Schematic dot chart, synthetic illustration: the typical fare paid was lower in mid-2022 to mid-2025 than in 2010-12."
      : "Dot chart: typical fare paid in 2024 dollars, 2010-12 and mid-2022 to mid-2025, island-wide and by airport, with the percent change. Lower at every airport.");
    const vals = rows.flatMap((r) => [r.start, r.end]);
    const ext = d3.extent(vals);
    const dom = schematic ? [70, 125] : [ext[0] - (ext[1] - ext[0]) * (mob ? 0.5 : 0.55), ext[1] + (ext[1] - ext[0]) * (mob ? 0.45 : 0.35)];
    const x = d3.scaleLinear().domain(dom).range([labelW + 8, W - changeW - (mob ? 8 : 24)]);
    const g = svg.append("g");
    drawAirportRule(g, labelW, W, lay.ruleY + (mob ? 18 : 10));
    const iw = R["ISLAND-WIDE"], yI = lay.y["ISLAND-WIDE"];
    // window labels: on narrow screens anchored away from each other so they never touch
    g.append("text").attr("x", mob ? x(iw.start) - 6 : x(iw.start)).attr("y", yI - 17).attr("text-anchor", mob ? "start" : "middle").attr("class", "t-muted t-bold").attr("font-size", 12.5).text("2010–12");
    g.append("text").attr("x", mob ? x(iw.end) + 6 : x(iw.end)).attr("y", yI - (mob ? 31 : 17)).attr("text-anchor", mob ? "end" : "middle").attr("class", "t-primary t-bold").attr("font-size", 12.5)
      .call((t) => { if (mob) { t.append("tspan").attr("x", x(iw.end) + 6).text("mid-2022 to"); t.append("tspan").attr("x", x(iw.end) + 6).attr("dy", "1.15em").text("mid-2025"); } else t.text("mid-2022 to mid-2025"); });
    if (changeW) g.append("text").attr("x", W).attr("y", yI - 17).attr("text-anchor", "end").attr("class", "t-muted t-bold").attr("font-size", 12).text("Change");
    UNIT_ORDER.forEach((u) => {
      const r = R[u], y = lay.y[u], isIW = u === "ISLAND-WIDE";
      g.append("text").attr("x", 0).attr("y", y).attr("dy", ".35em").attr("font-size", 13.5).attr("class", isIW ? "t-bold" : null).text(mob ? shortLabel(r.label) : r.label);
      g.append("line").attr("x1", x(r.end)).attr("x2", x(r.start)).attr("y1", y).attr("y2", y).attr("stroke", "var(--rule)").attr("stroke-width", 6).attr("stroke-linecap", "round");
      g.append("circle").attr("cx", x(r.start)).attr("cy", y).attr("r", 6).attr("fill", "var(--hist-mark)");
      g.append("circle").attr("cx", x(r.end)).attr("cy", y).attr("r", 6.5).attr("fill", "var(--primary)");
      if (!schematic) {
        g.append("text").attr("x", x(r.start) + 11).attr("y", y).attr("dy", ".35em").attr("class", "t-muted").attr("font-size", 12.5).attr("data-usd", r.start).text(money(r.start));
        g.append("text").attr("x", x(r.end) - 11).attr("y", y).attr("dy", ".35em").attr("text-anchor", "end").attr("class", "t-primary t-bold").attr("font-size", 12.5).attr("data-usd", r.end).text(money(r.end));
        if (changeW) g.append("text").attr("x", W).attr("y", y).attr("dy", ".35em").attr("text-anchor", "end").attr("class", isIW ? "t-bold" : null).attr("font-size", 13.5).attr("data-pct", r.change).text(pctSigned100(r.change));
      }
      const sup = support[u];
      const text = schematic
        ? `${r.label}: the typical fare paid was lower in mid-2022 to mid-2025 than in 2010-12. Synthetic illustration, direction only.`
        : `${r.label}: ${money(r.start)} in 2010-12, ${money(r.end)} in mid-2022 to mid-2025${hasChange ? `, ${pctSigned100(r.change)}` : ""}. Support for the broader price conclusion: ${sup.toLowerCase()}.`;
      hitTarget(g.append("rect").attr("x", 0).attr("y", y - rowH / 2).attr("width", W).attr("height", rowH), tip, container, {
        label: text,
        content: () => `<span class="tt-title">${r.label}</span>${schematic ? "Typical fare paid: <strong>lower</strong>." : `<span class="tt-hist">2010–12: ${money(r.start)}</span><br><span class="tt-recent">mid-2022 to mid-2025: ${money(r.end)}</span>${hasChange ? `<br>Change: ${pctSigned100(r.change)}` : ""}`}<br>Broader price conclusion: ${sup === "Limited support" ? "<strong>less certain</strong>" : "supported"}.<br><span class="tt-hist">Median fare paid, 2024 dollars.</span>`,
      });
    });
    // the qualification sits with the island-wide row (story spec §9.3, item 1)
    const qy = yI + 25, qx = labelW + 8;
    const q = g.append("text").attr("x", qx).attr("y", qy).attr("class", "t-qual t-bold").attr("font-size", 12);
    if (mob) { q.append("tspan").attr("x", qx).text("Island-wide: fares fell, but the broader"); q.append("tspan").attr("x", qx).attr("dy", "1.2em").text("price conclusion is less certain."); }
    else q.text("Island-wide: fares fell, but the broader price conclusion is less certain.");
    g.append("text").attr("x", qx).attr("y", H - 6).attr("class", "t-muted").attr("font-size", 11.5).text(mob ? "Median fare paid, 2024 dollars" : "Median fare paid, inflation-adjusted to 2024 dollars");
  });
  dataTable(details, {
    caption: "Typical (median) fare paid, 2024 dollars, DB1B 10% survey sample; whole dollars; change computed before rounding.",
    head: ["Unit", "2010–12", "mid-2022 to mid-2025", ...(hasChange ? ["Change"] : []), "Broader price conclusion"],
    rows: rows.map((r) => [r.label, money(r.start), money(r.end), ...(hasChange ? [pctSigned100(r.change)] : []), support[r.unit]]),
  });
}

/**
 * P1b · island-wide typical fare paid, quarter by quarter, with the two compared windows shaded and the data end.
 * `points` = [{t, v, label}] (t = decimal year at mid-quarter). One focusable overlay: the pointer picks the
 * nearest quarter, arrow keys step through quarters. No highest, lowest or average fare is labelled (R8).
 */
export function renderP1b(container, details, { points, schematic, money, windows }) {
  const tip = tooltip(container);
  mount(container, (W) => {
    const mob = W < BREAK;
    const m = { top: 34, right: mob ? 14 : 104, bottom: 58, left: schematic ? 16 : (mob ? 44 : 52) };
    const H = mob ? 290 : 330;
    const svg = svgFor(container, W, H, schematic
      ? "Schematic line, synthetic illustration."
      : "Line chart: island-wide typical fare paid each quarter, 2010Q1 to 2025Q2, in 2024 dollars, with the two compared windows shaded: 2010-12 and mid-2022 to mid-2025. Fare data end in mid-2025.");
    const x = d3.scaleLinear().domain([2009.9, 2025.9]).range([m.left, W - m.right]);
    const ext = d3.extent(points, (d) => d.v);
    const y = d3.scaleLinear().domain(schematic ? [70, 105] : [Math.max(0, ext[0] - 30), ext[1] + 20]).nice().range([H - m.bottom, m.top]);
    const g = svg.append("g");
    // shaded windows (historical mineral grey, recent Atlantic), restrained
    const W0 = { x0: 2010, x1: 2013, fill: "rgba(120,132,127,.14)", c: "var(--hist-mark)", cls: "t-muted", key: "start", label: "2010–12" };
    const W1 = { x0: 2022.5, x1: 2025.5, fill: "rgba(32,91,96,.10)", c: "var(--primary)", cls: "t-primary", key: "end", label: mob ? "mid-2022–mid-2025" : "mid-2022 to mid-2025" };
    [W0, W1].forEach((b) => {
      g.append("rect").attr("x", x(b.x0)).attr("y", m.top - 6).attr("width", x(b.x1) - x(b.x0)).attr("height", H - m.bottom - m.top + 6).attr("fill", b.fill);
      g.append("rect").attr("x", x(b.x0)).attr("y", H - m.bottom + 8).attr("width", x(b.x1) - x(b.x0)).attr("height", 5).attr("fill", b.c);
      g.append("text").attr("x", b.key === "start" ? x(b.x0) : x(b.x1)).attr("y", H - m.bottom + 28).attr("text-anchor", b.key === "start" ? "start" : "end").attr("class", `${b.cls} t-bold`).attr("font-size", 12).text(b.label);
    });
    // neutral bracket for 2020-21 (a period label, not a minimum)
    if (!schematic) {
      const bx0 = x(2020), bx1 = x(2022), by = m.top - 14;
      g.append("path").attr("d", `M${bx0},${by + 5}V${by}H${bx1}V${by + 5}`).attr("fill", "none").attr("stroke", "var(--hist-text)").attr("stroke-width", 1);
      g.append("text").attr("x", (bx0 + bx1) / 2).attr("y", by - 5).attr("text-anchor", "middle").attr("class", "t-muted").attr("font-size", 11.5).text(mob ? "2020–21: in neither window" : "2020–21: in neither compared window");
    }
    [2010, 2015, 2020, 2025].forEach((t) => g.append("text").attr("x", x(t)).attr("y", H - 6).attr("text-anchor", "middle").attr("class", "t-muted").attr("font-size", 12).text(t));
    if (!schematic) y.ticks(4).forEach((t) => {
      g.append("line").attr("x1", m.left).attr("x2", W - m.right).attr("y1", y(t)).attr("y2", y(t)).attr("stroke", "var(--rule)").attr("stroke-width", 1);
      g.append("text").attr("x", m.left - 8).attr("y", y(t)).attr("dy", ".35em").attr("text-anchor", "end").attr("class", "t-muted").attr("font-size", 12).text(money(t));
    });
    const line = d3.line().x((d) => x(d.t)).y((d) => y(d.v));
    g.append("path").datum(points).attr("d", line).attr("fill", "none").attr("stroke", "var(--primary)").attr("stroke-width", 2).attr("stroke-linejoin", "round").attr("stroke-dasharray", schematic ? "9 6" : null);
    const xe = x(2025.5);
    g.append("line").attr("x1", xe).attr("x2", xe).attr("y1", m.top - 6).attr("y2", H - m.bottom + 4).attr("stroke", "var(--hist-text)").attr("stroke-dasharray", "2 3");
    if (!mob) g.append("text").attr("x", xe + 8).attr("y", m.top + 6).attr("class", "t-muted").attr("font-size", 11.5)
      .call((t) => { t.append("tspan").attr("x", xe + 8).text("fare data"); t.append("tspan").attr("x", xe + 8).attr("dy", "1.15em").text("end mid-2025"); });
    else g.append("text").attr("x", xe - 4).attr("y", H - m.bottom - 6).attr("text-anchor", "end").attr("class", "t-muted").attr("font-size", 11).text("data end");
    if (schematic) return;
    const dot = g.append("circle").attr("r", 4).attr("fill", "var(--primary)").attr("stroke", "#fff").attr("stroke-width", 1.5).attr("visibility", "hidden");
    let cur = null;
    const overlay = g.append("rect").attr("x", m.left).attr("y", m.top).attr("width", W - m.right - m.left).attr("height", H - m.top - m.bottom)
      .attr("class", "hit hit-overlay").attr("tabindex", 0).attr("role", "img")
      .attr("aria-label", `Island-wide quarterly typical fare paid, ${points[0].label} to ${points.at(-1).label}. Use left and right arrow keys to step through quarters; the full series is in the data table.`);
    const inWin = (t) => (t >= W0.x0 && t < W0.x1 ? "2010–12 window" : t >= W1.x0 && t < W1.x1 ? "mid-2022 to mid-2025 window" : "outside both compared windows");
    const show = (i) => {
      cur = Math.max(0, Math.min(points.length - 1, i)); const d = points[cur];
      dot.attr("cx", x(d.t)).attr("cy", y(d.v)).attr("visibility", "visible");
      tip.show(`<span class="tt-title">${d.label}</span>${money(d.v)}<br><span class="tt-hist">${inWin(d.t)}</span>`, { x: x(d.t) - 1, y: y(d.v) - 8, w: 2, h: 2 });
    };
    const hide = () => { dot.attr("visibility", "hidden"); tip.hide(); cur = null; };
    const nearest = (ev) => { const [px] = d3.pointer(ev, overlay.node()); const t = x.invert(px); let best = 0; points.forEach((d, i) => { if (Math.abs(d.t - t) < Math.abs(points[best].t - t)) best = i; }); return best; };
    overlay.on("pointermove", (ev) => show(nearest(ev))).on("pointerdown", (ev) => { ev.stopPropagation(); show(nearest(ev)); })
      .on("mouseleave", hide).on("blur", hide).on("focus", () => show(cur ?? points.length - 1))
      .on("keydown", (ev) => {
        if (ev.key === "ArrowRight") { ev.preventDefault(); show((cur ?? -1) + 1); }
        else if (ev.key === "ArrowLeft") { ev.preventDefault(); show((cur ?? points.length) - 1); }
        else if (ev.key === "Escape") { hide(); overlay.node().blur(); }
      });
  });
  dataTable(details, {
    caption: schematic ? "Comparison windows." : "Island-wide typical fare paid each quarter, 2024 dollars, whole dollars (DB1B 10% survey sample; data end 2025Q2).",
    head: schematic ? ["Window", "Period"] : ["Quarter", "Typical fare paid", "Compared window"],
    rows: schematic ? [["Historical", windows.start], ["Recent", windows.end]]
      : points.map((d) => [d.label, money(d.v), d.t >= 2010 && d.t < 2013 ? "2010–12" : d.t >= 2022.5 && d.t < 2025.5 ? "mid-2022 to mid-2025" : "—"]),
  });
}
