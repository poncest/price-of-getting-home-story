// M1 · H3: island-wide scheduled seats per month, 2010-12 vs 2023-25 (supplementary check, DX2b; public T-100).
// Paired bars from zero. Busy and lean months (2010-12 share) are marked by bold labels and a small word;
// the subtraction test removed the group brackets and the mobile row shading (addendum 2 §B9.1).
// One focusable overlay: pointer picks the nearest month; arrow keys step through months.
import { BREAK, mount, svgFor, tooltip, dataTable } from "../ui.js";
import { pctSigned, int, MONTHS, MONTHS_ABBR } from "../format.js";

const GROUP_WORD = { peak: "busy", lean: "lean" };

export function renderM1(container, details, mdata) {
  const months = mdata.months;
  const tip = tooltip(container);
  const tipHtml = (d) => `<span class="tt-title">${MONTHS[d.month - 1]}${GROUP_WORD[d.group] ? ` · ${GROUP_WORD[d.group]} month` : ""}</span><span class="tt-hist">2010–12: ${int(d.seats_start)} seats</span><br><span class="tt-recent">2023–25: ${int(d.seats_end)} seats</span><br>Change: ${pctSigned(d.seats_change)}`;
  mount(container, (W) => {
    const mob = W < BREAK;
    const vmax = Math.max(...months.map((d) => d.seats_end));
    const svg = svgFor(container, W, mob ? 12 * 40 + 28 : 384,
      `Bar chart: island-wide scheduled seats in each month, 2010-12 and 2023-25. Every month gained seats, from ${pctSigned(Math.min(...months.map((d) => d.seats_change)))} to ${pctSigned(Math.max(...months.map((d) => d.seats_change)))}.`);
    const g = svg.append("g");
    let pos, overlay;
    const guide = g.append("rect").attr("fill", "var(--rule)").attr("fill-opacity", 0.5).attr("visibility", "hidden");
    if (!mob) {
      const ml = 46, mt = 30, mb = 46, H = 384, pw = W - ml - 6, ph = H - mt - mb, band = pw / 12, bw = Math.min(24, (band - 14) / 2);
      const y = d3.scaleLinear().domain([0, vmax * 1.06]).range([mt + ph, mt]);
      guide.attr("y", mt - 26).attr("height", ph + 26).attr("width", band);
      y.ticks(4).forEach((t) => {
        g.insert("line", ":first-child").attr("x1", ml).attr("x2", W - 6).attr("y1", y(t)).attr("y2", y(t)).attr("stroke", "var(--rule)");
        g.append("text").attr("x", ml - 8).attr("y", y(t)).attr("dy", ".35em").attr("text-anchor", "end").attr("class", "t-muted").attr("font-size", 12).text(t ? `${t / 1000}k` : "0");
      });
      months.forEach((d, i) => {
        const cx = ml + band * i + band / 2;
        g.append("rect").attr("x", cx - bw - 1).attr("y", y(d.seats_start)).attr("width", bw).attr("height", y(0) - y(d.seats_start)).attr("fill", "var(--hist-mark)");
        g.append("rect").attr("x", cx + 1).attr("y", y(d.seats_end)).attr("width", bw).attr("height", y(0) - y(d.seats_end)).attr("fill", "var(--primary)");
        g.append("text").attr("x", cx + 1 + bw / 2).attr("y", y(d.seats_end) - 7).attr("text-anchor", "middle").attr("font-size", 12.5).attr("class", "t-primary t-bold").attr("data-value", d.seats_change).text(pctSigned(d.seats_change));
        g.append("text").attr("x", cx).attr("y", y(0) + 18).attr("text-anchor", "middle").attr("font-size", 13).attr("class", d.group !== "other" ? "t-bold" : "t-muted").text(MONTHS_ABBR[i]);
        if (GROUP_WORD[d.group]) g.append("text").attr("x", cx).attr("y", y(0) + 34).attr("text-anchor", "middle").attr("font-size", 11.5).attr("class", "t-muted").text(GROUP_WORD[d.group]);
      });
      g.append("line").attr("x1", ml).attr("x2", W - 6).attr("y1", y(0)).attr("y2", y(0)).attr("stroke", "var(--text)");
      pos = (i) => ({ x: ml + band * i, y: mt - 26, w: band, h: 2 });
      overlay = g.append("rect").attr("x", ml).attr("y", mt - 26).attr("width", pw).attr("height", ph + 26 + mb);
      overlay.datum({ pick: (px) => Math.floor((px - ml) / band) });
    } else {
      const lw = 58, rw = 50, rowH = 40, bh = 12, H = 12 * rowH + 28, pw = W - lw - rw;
      const x = d3.scaleLinear().domain([0, vmax * 1.02]).range([lw, lw + pw]);
      guide.attr("x", 0).attr("width", W).attr("height", rowH);
      months.forEach((d, i) => {
        const y0 = i * rowH;
        g.append("text").attr("x", 2).attr("y", y0 + 17).attr("font-size", 13.5).attr("class", d.group !== "other" ? "t-bold" : null).text(MONTHS_ABBR[i]);
        if (GROUP_WORD[d.group]) g.append("text").attr("x", 2).attr("y", y0 + 32).attr("font-size", 10.5).attr("class", "t-muted").text(GROUP_WORD[d.group]);
        g.append("rect").attr("x", lw).attr("y", y0 + 7).attr("width", x(d.seats_start) - lw).attr("height", bh).attr("fill", "var(--hist-mark)");
        g.append("rect").attr("x", lw).attr("y", y0 + 7 + bh + 2).attr("width", x(d.seats_end) - lw).attr("height", bh).attr("fill", "var(--primary)");
        g.append("text").attr("x", W - 2).attr("y", y0 + 25).attr("text-anchor", "end").attr("font-size", 13).attr("class", "t-primary t-bold").attr("data-value", d.seats_change).text(pctSigned(d.seats_change));
      });
      g.append("line").attr("x1", lw).attr("x2", lw).attr("y1", 0).attr("y2", 12 * rowH).attr("stroke", "var(--text)");
      x.ticks(3).forEach((t) => g.append("text").attr("x", x(t)).attr("y", H - 6).attr("text-anchor", t ? "middle" : "start").attr("font-size", 11.5).attr("class", "t-muted").text(t ? `${t / 1000}k` : "0"));
      pos = (i) => ({ x: lw, y: i * rowH, w: pw, h: rowH });
      overlay = g.append("rect").attr("x", 0).attr("y", 0).attr("width", W).attr("height", 12 * rowH);
      overlay.datum({ pick: (px, py) => Math.floor(py / rowH) });
    }
    let cur = null;
    overlay.attr("class", "hit hit-overlay").attr("tabindex", 0).attr("role", "img")
      .attr("aria-label", "Monthly scheduled seats: " + months.map((d) => `${MONTHS[d.month - 1]} ${int(d.seats_start)} in 2010-12, ${int(d.seats_end)} in 2023-25, ${pctSigned(d.seats_change)}`).join("; ") + ". Use the arrow keys to step through months.");
    const show = (i) => {
      cur = Math.max(0, Math.min(11, i)); const b = pos(cur);
      if (mob) guide.attr("y", b.y).attr("visibility", "visible"); else guide.attr("x", b.x).attr("visibility", "visible");
      tip.show(tipHtml(months[cur]), b);
    };
    const hide = () => { guide.attr("visibility", "hidden"); tip.hide(); cur = null; };
    const pick = (ev) => { const [px, py] = d3.pointer(ev, overlay.node()); return overlay.datum().pick(px, py); };
    overlay.on("pointermove", (ev) => show(pick(ev))).on("pointerdown", (ev) => { ev.stopPropagation(); show(pick(ev)); })
      .on("mouseleave", hide).on("blur", hide).on("focus", () => show(cur ?? 8))
      .on("keydown", (ev) => {
        if (ev.key === "ArrowRight" || ev.key === "ArrowDown") { ev.preventDefault(); show((cur ?? -1) + 1); }
        else if (ev.key === "ArrowLeft" || ev.key === "ArrowUp") { ev.preventDefault(); show((cur ?? 12) - 1); }
        else if (ev.key === "Escape") { hide(); overlay.node().blur(); }
      });
  });
  dataTable(details, {
    caption: "Island-wide scheduled seats in each month, median of the three window years (supplementary check; BTS T-100). Busy and lean: the three months with the highest and lowest 2010–12 share of the year.",
    head: ["Month", "Group", "2010–12", "2023–25", "Change"],
    rows: months.map((d) => [MONTHS[d.month - 1], GROUP_WORD[d.group] || "neither", int(d.seats_start), int(d.seats_end), pctSigned(d.seats_change)]),
  });
}
