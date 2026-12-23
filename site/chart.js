// Concentration-time profiles, one line per subject. One hue; the chosen subject is emphasised.
const NS = "http://www.w3.org/2000/svg";
const make = (tag, attributes = {}, text) => { const e = document.createElementNS(NS, tag); for (const [k, v] of Object.entries(attributes)) e.setAttribute(k, v); if (text !== undefined) e.textContent = text; return e; };
export const short = v => v === null || v === undefined ? "" : typeof v === "number" ? (v !== 0 && (Math.abs(v) >= 1e6 || Math.abs(v) < 1e-4) ? v.toExponential(3) : String(Number(v.toPrecision(4)))) : String(v);
const ticks = (max, count) => { const raw = max / count, p = 10 ** Math.floor(Math.log10(raw)), step = [1, 2, 2.5, 5, 10].map(m => m * p).find(s => s >= raw * .999); const out = []; for (let v = 0; v <= max * 1.0001; v += step) out.push(Number(v.toPrecision(12))); return out; };

export function draw(host, points, options) {
  const { log, chosen, end, unit, fit, tall, partial, starts = [], span, onPick } = options, width = Math.max(280, host.clientWidth), height = width < 520 ? 270 : tall ? 235 : 195;
  const m = { l: 58, r: chosen ? 62 : 16, t: 10, b: 40 }, shown = points.filter(p => p.t !== null && p.c !== null && (!log || p.c > 0));
  host.replaceChildren();
  if (!shown.length) { host.textContent = "表示できる濃度がありません。"; return { hidden: points.length }; }
  const from = span?.from ?? 0, maxT = Math.max(...shown.map(p => p.t), span?.to ?? 0) || 1, maxC = Math.max(...shown.map(p => p.c), ...starts.map(s => s.value)) || 1, minC = Math.min(...shown.map(p => p.c));
  // With time since the first dose, the axis starts near the samples instead of at 0.
  const minT = Math.min(...shown.map(p => p.t), span?.from ?? 0), lowT = span && minT > maxT / 3 ? Math.floor(minT / 12) * 12 : 0;
  const xs = lowT ? ticks(maxT - lowT, 5).map(v => v + lowT) : maxT > 10 && maxT <= 72 ? Array.from({ length: Math.floor(maxT / (maxT > 30 ? 12 : 4)) + 1 }, (_, i) => i * (maxT > 30 ? 12 : 4)) : ticks(maxT, 5);
  const low = Math.floor(Math.log10(minC)), high = Math.ceil(Math.log10(maxC)) || 1, ys = log ? Array.from({ length: Math.max(high, low + 1) - low + 1 }, (_, i) => 10 ** (low + i)) : ticks(maxC * 1.04, 4);
  const top = log ? ys.at(-1) : maxC * 1.04, x = t => m.l + (t - lowT) / (maxT - lowT) * (width - m.l - m.r);
  const y = c => m.t + (height - m.t - m.b) * (log ? 1 - (Math.log10(c) - low) / (Math.log10(top) - low) : 1 - c / top);
  const svg = make("svg", { viewBox: `0 0 ${width} ${height}`, width, height, role: "img", "aria-label": `被験者ごとの濃度推移図（${log ? "対数" : "線形"}目盛）。値は入力データの表で確認できます。` });
  if (span) svg.append(make("rect", { class: "span", x: x(span.from), y: m.t, width: x(span.to) - x(span.from), height: height - m.t - m.b }));
  for (const v of ys) { svg.append(make("line", { class: "grid", x1: m.l, x2: width - m.r, y1: y(v), y2: y(v) }), make("text", { class: "tick", x: m.l - 8, y: y(v) + 4, "text-anchor": "end" }, v.toLocaleString("en-US", { maximumSignificantDigits: 3 }))); }
  for (const v of xs) svg.append(make("text", { class: "tick", x: x(v), y: height - m.b + 18, "text-anchor": "middle" }, v));
  svg.append(make("line", { class: "axis", x1: m.l, x2: width - m.r, y1: height - m.b, y2: height - m.b }), make("text", { class: "label", x: (m.l + width - m.r) / 2, y: height - 6, "text-anchor": "middle" }, "投与後時間（h）"),
    make("text", { class: "label", transform: `translate(13 ${(height - m.b + m.t) / 2}) rotate(-90)`, "text-anchor": "middle" }, `濃度（${unit || "単位なし"}）`));
  if (end && end <= maxT) { const near = x(end) > width - 130; svg.append(make("line", { class: "end", x1: x(end), x2: x(end), y1: m.t, y2: height - m.b }), make("text", { class: "label", x: x(end) + (near ? -6 : 6), y: m.t + 10, "text-anchor": near ? "end" : "start" }, `${partial ? "AUCを求める時刻" : "解析終了"} ${end} h`)); }
  const groups = Map.groupBy(shown, p => p.key), order = [...groups].sort((a, b) => (a[0] === chosen) - (b[0] === chosen));
  for (const [key, list] of order) { list.sort((a, b) => a.t - b.t);
    const state = !chosen ? "" : key === chosen ? " on" : " off";
    svg.append(make("path", { class: "profile" + state, d: list.map((p, i) => `${i ? "L" : "M"}${x(p.t).toFixed(1)} ${y(p.c).toFixed(1)}`).join("") }));
    if (key === chosen) { for (const p of list) svg.append(make("circle", { class: "dot", cx: x(p.t), cy: y(p.c), r: 4 })); const last = list.at(-1); svg.append(make("text", { class: "name", x: x(last.t) + 8, y: y(last.c) + 4 }, last.id)); } }
  // The regression behind t1/2: straight on a log axis, so drawn only there.
  if (log && fit) {
    const at = t => Math.exp(fit.intercept + fit.slope * t);
    svg.append(make("line", { class: "fit-line", x1: x(fit.start), y1: y(at(fit.start)), x2: x(fit.end), y2: y(at(fit.end)) }));
    for (const p of groups.get(chosen) ?? []) if (fit.points.has(p.t)) svg.append(make("circle", { class: "fit-dot", cx: x(p.t), cy: y(p.c), r: 5 }));
  }
  // The back-extrapolated C0: a straight line on a log axis, so a curve on a linear one.
  const start = starts.find(s => s.key === chosen);
  if (start) { const at = t => start.value * Math.exp(start.slope * t);
    svg.append(make("path", { class: "fit-line start-line", fill: "none", d: Array.from({ length: 13 }, (_, i) => i / 12 * start.to).map((t, i) => `${i ? "L" : "M"}${x(from + t).toFixed(1)} ${y(at(t)).toFixed(1)}`).join("") }), make("circle", { class: "fit-dot", cx: x(from), cy: y(start.value), r: 5 })); }
  const mark = make("circle", { class: "dot", r: 5, visibility: "hidden" }), tip = document.createElement("div"); tip.className = "tip"; tip.hidden = true; svg.append(mark);
  const nearest = e => { const box = svg.getBoundingClientRect(), px = (e.clientX - box.left) * width / box.width, py = (e.clientY - box.top) * height / box.height; let best = null, far = 1600;
    for (const p of shown) { const d = (x(p.t) - px) ** 2 + (y(p.c) - py) ** 2; if (d < far) { far = d; best = p; } } return best; };
  const hide = () => { tip.hidden = true; mark.setAttribute("visibility", "hidden"); };
  svg.addEventListener("pointermove", e => { const p = nearest(e); if (!p) return hide(); mark.setAttribute("cx", x(p.t)); mark.setAttribute("cy", y(p.c)); mark.setAttribute("visibility", "visible");
    const name = document.createElement("strong"); name.textContent = p.id; tip.replaceChildren(name, document.createElement("br"), `${short(p.t)} h　${short(p.c)} ${unit}`); tip.hidden = false;
    tip.style.left = Math.min(Math.max(x(p.t) + 12, 0), width - 160) + "px"; tip.style.top = Math.max(y(p.c) - 54, 0) + "px"; });
  svg.addEventListener("pointerleave", hide); svg.addEventListener("click", e => { const p = nearest(e); onPick(p && p.key !== chosen ? p.key : ""); });
  host.append(svg, tip);
  return { hidden: points.length - shown.length };
}
