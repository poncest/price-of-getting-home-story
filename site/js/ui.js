// Shared UI: responsive mounting, one tooltip per chart, hit targets, data tables.
// Interaction is hover, tap and keyboard only. No animation.

export const BREAK = 600;

/** Re-draw a chart whenever its container width changes. */
export function mount(container, draw) {
  let lastW = 0;
  const render = () => {
    const w = Math.round(container.getBoundingClientRect().width);
    if (!w || w === lastW) return;
    lastW = w;
    container.querySelectorAll("svg").forEach((s) => s.remove());
    draw(w);
  };
  new ResizeObserver(render).observe(container);
  render();
}

/** Create the SVG for a chart. `label` is the accessible name of the graphic. */
export function svgFor(container, w, h, label) {
  const svg = d3.select(container).insert("svg", ".tooltip")
    .attr("viewBox", `0 0 ${w} ${h}`).attr("width", w).attr("height", h)
    .attr("role", "group").attr("aria-label", label);
  return svg;
}

/** One tooltip element per chart container. */
export function tooltip(container) {
  let tip = container.querySelector(".tooltip");
  if (!tip) {
    tip = document.createElement("div");
    tip.className = "tooltip"; tip.hidden = true; tip.setAttribute("role", "tooltip");
    tip.id = `${container.id || "chart"}-tip`;
    container.appendChild(tip);
  }
  const show = (html, box) => {
    tip.innerHTML = html; tip.hidden = false;
    const cw = container.clientWidth, tw = tip.offsetWidth, th = tip.offsetHeight;
    let left = box.x + box.w / 2 - tw / 2; left = Math.max(0, Math.min(cw - tw, left));
    let top = box.y - th - 8; if (top < 0) top = box.y + box.h + 8;
    tip.style.left = `${left}px`; tip.style.top = `${top}px`;
  };
  const hide = () => { tip.hidden = true; };
  return { show, hide, el: tip };
}

/**
 * Attach hover / tap / keyboard behaviour to a focusable hit target.
 * `content()` returns tooltip HTML; `label` is the same information as plain text
 * for screen readers (so the tooltip is never the only route to the data).
 */
export function hitTarget(sel, tip, container, { content, label, onActivate, onDeactivate }) {
  const node = sel.node();
  sel.attr("class", "hit").attr("tabindex", 0).attr("role", "img").attr("aria-label", label);
  const box = () => {
    const r = node.getBoundingClientRect(), c = container.getBoundingClientRect();
    return { x: r.left - c.left, y: r.top - c.top, w: r.width, h: r.height };
  };
  const on = () => { container.querySelectorAll(".hit.is-active").forEach((n) => n.classList.remove("is-active")); node.classList.add("is-active"); tip.show(content(), box()); onActivate && onActivate(); };
  const off = () => { node.classList.remove("is-active"); tip.hide(); onDeactivate && onDeactivate(); };
  sel.on("mouseenter", on).on("mouseleave", off).on("focus", on).on("blur", off)
     .on("pointerdown", (ev) => { if (ev.pointerType !== "mouse") { ev.stopPropagation(); node.classList.contains("is-active") ? off() : on(); } })
     .on("keydown", (ev) => { if (ev.key === "Escape") { off(); node.blur(); } });
  return { on, off };
}

/** Close any open tooltip when tapping outside a chart. */
export function closeOnOutsideTap() {
  document.addEventListener("pointerdown", (ev) => {
    if (ev.target.closest && ev.target.closest(".hit")) return;
    document.querySelectorAll(".hit.is-active").forEach((n) => n.classList.remove("is-active"));
    document.querySelectorAll(".tooltip").forEach((t) => (t.hidden = true));
  });
}

/** Expandable, accessible data table built from the same contract data. */
export function dataTable(details, { caption, head, rows }) {
  details.innerHTML = "";
  const s = document.createElement("summary"); s.textContent = "Show the data"; details.appendChild(s);
  const wrap = document.createElement("div"); wrap.className = "table-wrap"; wrap.tabIndex = 0; wrap.setAttribute("role", "region"); wrap.setAttribute("aria-label", `Data table: ${caption}`); details.appendChild(wrap);
  const t = document.createElement("table"); wrap.appendChild(t);
  const c = document.createElement("caption"); c.textContent = caption; t.appendChild(c);
  const th = t.createTHead().insertRow();
  head.forEach((h) => { const e = document.createElement("th"); e.scope = "col"; e.textContent = h; th.appendChild(e); });
  const tb = t.createTBody();
  rows.forEach((r) => { const tr = tb.insertRow(); r.forEach((v, i) => { const cell = i === 0 ? document.createElement("th") : document.createElement("td"); if (i === 0) cell.scope = "row"; cell.textContent = v; tr.appendChild(cell); }); });
}

export const esc = (s) => String(s).replace(/[&<>"]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" }[c]));
