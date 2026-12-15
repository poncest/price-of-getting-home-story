// B1 · H2: Puerto Rico vs US domestic scheduled seats (supplementary check, DX3; public T-100).
// The benchmark is an outline bar (owner, addendum 2 §B9): never a new hue, never the historical grey.
import { BREAK, mount, svgFor, tooltip, hitTarget, dataTable } from "../ui.js";
import { pctSigned, int } from "../format.js";

const seatsShort = (x) => (x >= 1e8 ? `${int(x / 1e6)} M` : `${(x / 1e6).toFixed(1)} M`);

export function renderB1(container, details, bench) {
  const rows = ["pr_in", "national"].map((s) => bench.units.find((u) => u.scope === s));
  const tip = tooltip(container);
  const names = { pr_in: ["Puerto Rico", "from the US mainland"], national: ["US domestic", "50 states and DC"] };
  mount(container, (W) => {
    const mob = W < BREAK;
    const labW = mob ? 0 : 190, valW = mob ? 64 : 260, barH = mob ? 24 : 32, rowH = mob ? 96 : 64;
    const maxV = Math.max(...rows.map((r) => r.seats_change));
    const x = d3.scaleLinear().domain([0, maxV * 1.1]).range([labW, W - valW]);
    const H = rows.length * rowH;
    const svg = svgFor(container, W, H, `Bar chart: scheduled seats a year grew ${pctSigned(rows[0].seats_change)} to Puerto Rico and ${pctSigned(rows[1].seats_change)} for US domestic flights, 2010-12 to 2023-25.`);
    const g = svg.append("g");
    rows.forEach((d, i) => {
      const pr = d.scope === "pr_in", y0 = i * rowH, by = mob ? y0 + 50 : y0 + (rowH - barH) / 2;
      const [name, sub] = names[d.scope];
      g.append("text").attr("x", 0).attr("y", mob ? y0 + 16 : by + barH / 2 - 3).attr("font-size", 15).attr("class", "t-bold").text(name);
      g.append("text").attr("x", 0).attr("y", mob ? y0 + 33 : by + barH / 2 + 14).attr("font-size", 12.5).attr("class", "t-muted").text(mob ? `${sub} · ${seatsShort(d.seats_start)} → ${seatsShort(d.seats_end)} seats` : sub);
      const w = x(d.seats_change) - x(0);
      if (pr) g.append("rect").attr("x", x(0)).attr("y", by).attr("width", w).attr("height", barH).attr("fill", "var(--primary)");
      else g.append("rect").attr("x", x(0) + 0.75).attr("y", by + 0.75).attr("width", w - 1.5).attr("height", barH - 1.5).attr("fill", "none").attr("stroke", "var(--text)").attr("stroke-width", 1.5).attr("class", "b1-benchmark");
      if (mob) g.append("line").attr("x1", x(0)).attr("x2", x(0)).attr("y1", by - 4).attr("y2", by + barH + 4).attr("stroke", "var(--text)").attr("stroke-width", 1);
      const tx = x(d.seats_change) + 10;
      g.append("text").attr("x", tx).attr("y", by + barH / 2).attr("dy", ".35em").attr("font-size", mob ? 18 : 22).attr("class", pr ? "t-primary t-bold" : "t-bold").attr("data-value", d.seats_change).text(pctSigned(d.seats_change));
      if (!mob) g.append("text").attr("x", tx + 72).attr("y", by + barH / 2).attr("dy", ".35em").attr("font-size", 13).attr("class", "t-muted").text(`${seatsShort(d.seats_start)} → ${seatsShort(d.seats_end)} seats a year`);
      const label = `${name}: ${int(d.seats_start)} scheduled seats a year in 2010-12, ${int(d.seats_end)} in 2023-25, ${pctSigned(d.seats_change)}.`;
      hitTarget(g.append("rect").attr("x", 0).attr("y", y0 + (mob ? 4 : 0)).attr("width", W).attr("height", rowH - (mob ? 8 : 0)), tip, container, {
        label,
        content: () => `<span class="tt-title">${name} · scheduled seats a year</span><span class="tt-hist">2010–12: ${int(d.seats_start)}</span><br><span class="tt-recent">2023–25: ${int(d.seats_end)}</span><br>Change: ${pctSigned(d.seats_change)}<br><span class="tt-hist">Median of each three-year window.</span>`,
      });
    });
    if (!mob) g.append("line").attr("x1", x(0)).attr("x2", x(0)).attr("y1", 0).attr("y2", H).attr("stroke", "var(--text)").attr("stroke-width", 1);
  });
  dataTable(details, {
    caption: "Scheduled seats a year, median of each three-year window (supplementary check; BTS T-100). US domestic excludes Puerto Rico and the territories.",
    head: ["Scope", "2010–12", "2023–25", "Change"],
    rows: rows.map((d) => [names[d.scope].join(", "), int(d.seats_start), int(d.seats_end), pctSigned(d.seats_change)]),
  });
}
