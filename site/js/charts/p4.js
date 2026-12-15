// P4 · Airports: compact comparative ledger, one shared scale, three measures
// (ACCESS · Seats, ACCESS · Nonstop origins (count), TIMING · Seasonal gap (relative)).
import { BREAK, mount, svgFor, tooltip, hitTarget, dataTable } from "../ui.js";
import { pctSigned, int, num, share, shortLabel, pct1, MONTHS } from "../format.js";

const AIRPORTS = ["SJU", "BQN", "PSE"];

export function renderP4(container, details, access, gap) {
  const A = Object.fromEntries(access.units.map((u) => [u.unit, u]));
  const G = Object.fromEntries(gap.units.map((u) => [u.unit, u]));
  const strips = [
    { title: "ACCESS · Seats", get: (u) => A[u].seats, fmt: int, what: "scheduled seats a year" },
    { title: "ACCESS · Nonstop origins (count)", get: (u) => A[u].nonstop_origins, fmt: num, what: "mainland airports with nonstop service, median per month" },
    { title: "TIMING · Seasonal gap (relative)", get: (u) => G[u], fmt: share, what: "busiest minus leanest month, as a share of the average month" },
  ];
  const tip = tooltip(container);
  mount(container, (W) => {
    const mob = W < BREAK;
    const labelW = mob ? 82 : 128, rowH = 44, headH = 30, stripGap = mob ? 22 : 28;
    const stripW = mob ? W : (W - stripGap * 2) / 3;
    const stripH = headH + rowH * 3 + 6;
    const H = mob ? stripH * 3 + stripGap * 2 : stripH;
    const svg = svgFor(container, W, H, "Lollipop charts on one shared scale: percent change for each airport in seats, nonstop mainland origins and seasonal gap, 2010-12 to 2023-25");
    strips.forEach((s, i) => {
      const ox = mob ? 0 : i * (stripW + stripGap), oy = mob ? i * (stripH + stripGap) : 0;
      const g = svg.append("g").attr("transform", `translate(${ox},${oy})`);
      const x = d3.scaleLinear().domain([-0.6, 1.1]).range([labelW + (mob ? 18 : 6), stripW - 46]);
      g.append("text").attr("x", 0).attr("y", 15).attr("class", "t-strip").attr("font-size", 13).text(s.title);
      g.append("line").attr("x1", x(0)).attr("x2", x(0)).attr("y1", headH - 4).attr("y2", headH + rowH * 3).attr("stroke", "var(--hist-text)").attr("stroke-width", 1);
      AIRPORTS.forEach((u, j) => {
        const v = s.get(u), y = headH + rowH * j + rowH / 2;
        g.append("text").attr("x", 0).attr("y", y).attr("dy", ".35em").attr("font-size", 13).text(mob ? shortLabel(A[u].label) : A[u].label);
        g.append("line").attr("x1", x(0)).attr("x2", x(v.change)).attr("y1", y).attr("y2", y).attr("stroke", "var(--primary)").attr("stroke-width", 2.5);
        g.append("circle").attr("cx", x(v.change)).attr("cy", y).attr("r", 4.5).attr("fill", "var(--primary)");
        const neg = v.change < 0;
        g.append("text").attr("x", x(v.change) + (neg ? -9 : 9)).attr("y", y).attr("dy", ".35em").attr("text-anchor", neg ? "end" : "start").attr("class", "t-bold").attr("font-size", 13).attr("data-value", v.change).text(pctSigned(v.change));
        const label = `${A[u].label}, ${s.title}: ${s.fmt(v.start)} in 2010-12, ${s.fmt(v.end)} in 2023-25, ${pctSigned(v.change)}${i === 2 ? " relative change" : ""}.`;
        hitTarget(g.append("rect").attr("x", 0).attr("y", y - rowH / 2).attr("width", stripW).attr("height", rowH), tip, container, {
          label,
          content: () => `<span class="tt-title">${shortLabel(A[u].label)} · ${s.title}</span><span class="tt-hist">2010–12: ${s.fmt(v.start)}</span><br><span class="tt-recent">2023–25: ${s.fmt(v.end)}</span><br>Change: ${pctSigned(v.change)}${i === 2 ? " (relative, not percentage points)" : ""}<br><span class="tt-hist">${s.what}.</span>`,
        });
      });
    });
  });
  dataTable(details, {
    caption: "Individual airports, 2010–12 vs 2023–25. Seasonal gap: busiest minus leanest month of seats, each as a share of the year's average month; change is relative.",
    head: ["Airport", "Seats 2010–12", "Seats 2023–25", "Change", "Nonstop origins 2010–12", "2023–25", "Change", "Seasonal gap 2010–12", "2023–25", "Relative change"],
    rows: AIRPORTS.map((u) => [A[u].label, int(A[u].seats.start), int(A[u].seats.end), pctSigned(A[u].seats.change), num(A[u].nonstop_origins.start), num(A[u].nonstop_origins.end), pctSigned(A[u].nonstop_origins.change), share(G[u].start), share(G[u].end), pctSigned(G[u].change)]),
  });
}

/** One airport-specific sentence per airport (wording from story spec §9.3 / §11.3), filled from the contract. */
export function airportSentences(access, gap, summary, cleared, context) {
  const A = Object.fromEntries(access.units.map((u) => [u.unit, u]));
  const G = Object.fromEntries(gap.units.map((u) => [u.unit, u]));
  const fs = summary.timing.fare_seasonality;
  const C4 = Object.fromEntries(cleared.values.c4.units.map((u) => [u.unit, u]));   // values at SJU; direction only at BQN, PSE
  if (C4.BQN.direction !== fs.BQN || C4.PSE.direction !== fs.PSE) throw new Error("fare seasonality directions disagree between contract files");
  // Supplementary check (DX2b): months with fewer scheduled seats than in 2010-12, if any.
  const lost = (u) => { const m = (context?.airport_months_fewer_seats || {})[u] || []; return m.length ? ` Supplementary check: in ${m.map((k) => MONTHS[k - 1]).join(" and ")}, it had fewer scheduled seats than in 2010–12.` : ""; };
  return {
    SJU: `San Juan carries most of the service. Seats ${pctSigned(A.SJU.seats.change)} and nonstop mainland origins ${pctSigned(A.SJU.nonstop_origins.change)}. Its seasonal gap widened (${pctSigned(G.SJU.change)}, relative), and typical quarterly fares sat further from their annual level (${pct1(C4.SJU.start_pct)} to ${pct1(C4.SJU.end_pct)}).${lost("SJU")}`,
    BQN: `Aguadilla gained seats (${pctSigned(A.BQN.seats.change)}); its median count of nonstop mainland origins rose from ${num(A.BQN.nonstop_origins.start)} to ${num(A.BQN.nonstop_origins.end)}. Its seasonal gap narrowed (${pctSigned(G.BQN.change)}, relative) while typical fares became ${fs.BQN} across the year.${lost("BQN")}`,
    PSE: `Ponce gained seats (${pctSigned(A.PSE.seats.change)}); its median count of nonstop mainland origins was unchanged at ${num(A.PSE.nonstop_origins.start)} (the count, not necessarily the same airports). Its seasonal gap widened sharply (${pctSigned(G.PSE.change)}, relative) while typical fares became ${fs.PSE}.${lost("PSE")}`,
  };
}
