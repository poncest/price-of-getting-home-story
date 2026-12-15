// Shared row layout: island-wide row set apart above a "BY AIRPORT" rule (story spec §9.3, item 2).
export const UNIT_ORDER = ["ISLAND-WIDE", "SJU", "BQN", "PSE"];

export function rowLayout({ top, rowH, gap }) {
  const y = {};
  y["ISLAND-WIDE"] = top + rowH / 2;
  const ruleY = top + rowH + gap * 0.45;
  const airportsTop = top + rowH + gap;
  ["SJU", "BQN", "PSE"].forEach((u, i) => (y[u] = airportsTop + rowH * i + rowH / 2));
  return { y, ruleY, bottom: airportsTop + rowH * 3 };
}

export function drawAirportRule(g, x0, x1, ruleY) {
  g.append("line").attr("x1", x0).attr("x2", x1).attr("y1", ruleY).attr("y2", ruleY).attr("stroke", "var(--rule)").attr("stroke-width", 1);
  g.append("text").attr("x", x0).attr("y", ruleY + 14).attr("class", "t-muted t-bold").attr("font-size", 10.5).attr("letter-spacing", ".06em").text("BY AIRPORT");
}
