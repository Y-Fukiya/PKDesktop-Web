import { startDuck, openTable, runSql, startR, runNca, loadTable, readSas } from "./engine.js?v=8";
import { draw, short } from "./chart.js?v=8";
import { suggestInterval, intervalProblem, decode, parseCsv, checked, guess, normalise, routeOf, ROUTES, MAX_BYTES, CANONICAL } from "./import.js?v=8";
const $ = id => document.getElementById(id), all = q => [...document.querySelectorAll(q)];
const DATA = {
  oral: ["経口・単回投与", "12例、100 mg、48 hまで"],
  steady: ["経口・反復投与（定常状態）", "10例、100 mgを12時間ごと。7日目の1投与間隔"],
  lowdose: ["経口・低用量（BLQと欠測あり）", "8例、5 mg。全点BLQの例、時刻・濃度の欠測を含む"],
  iv: ["静注ボーラス", "6例、50 mg。投与直後（0 h）の採血なし"] };
const NAME = { CMAX: "Cmax", TMAX: "Tmax", AUCLST: "AUClast", AUCINT: "AUCINT", LAMZ: "λz", LAMZHL: "t½", AUCIFO: "AUCinf", AUCPEO: "外挿率", CLFO: "CL/F", VZFO: "Vz/F", C0: "C0", AUCPBEO: "逆外挿率", CLO: "CL", VZO: "Vz", AUCTAU: "AUCtau", CMIN: "Cmin", CAVG: "Cavg", FLUCP: "変動率", CLFTAU: "CL/F", CLTAU: "CL" };
const ORDER = ["CMAX", "TMAX", "CMIN", "C0", "AUCTAU", "CAVG", "FLUCP", "CLFTAU", "CLTAU", "AUCLST", "AUCINT", "LAMZHL", "AUCIFO", "AUCPEO", "AUCPBEO", "CLFO", "VZFO", "CLO", "VZO", "LAMZ"];
const GROUPS = { STUDYID: "試験", PERIOD: "投与期", ANALYTE: "測定対象" };
const DEFAULT_SQL = "SELECT *\nFROM data\nORDER BY ID, TIME_H";
const state = { c0: "none", mine: null, vary: [], stratum: "", keys: new Map(), dataset: "oral", sql: DEFAULT_SQL, input: null, result: null, key: "", scale: "linear", chosen: "", busy: false };
const report = window.report = { errors: [], times: {}, state };
const began = performance.now(), message = e => String(e?.message ?? e).replace(/^Error( in [^:]*)?:\s*/, "").split(/\n\s*LINE \d+:/)[0].trim();
const restore = t => ({ names: t.names, types: t.types, columns: t.columns.map((c, i) => t.types[i] === "number" ? c.map(v => v === null ? null : Number(v)) : c) });
const column = (t, n) => t.columns[t.names.indexOf(n)];
// A profile is one subject in one period (or study, or analyte). Names stay short while there is only one.
const stratumOf = (t, i) => state.vary.map(g => `${GROUPS[g]} ${column(t, g)[i]}`).join("・");
const profileOf = (t, i) => { const id = column(t, "ID")[i], s = stratumOf(t, i); return s ? `${id}（${s}）` : String(id); };
function problem(t) {
  const missing = ["ID", "TIME_H", "CONC"].filter(n => !t.names.includes(n)); if (missing.length) return `${missing.join("、")}の列がありません。SQLを確認してください。`;
  if (!t.columns[0].length) return "条件に合うデータがありません。SQLを確認してください。";
  const text = ["TIME_H", "CONC"].filter(n => t.types[t.names.indexOf(n)] !== "number"); if (text.length) return `${text.join("と")}は数値の列にしてください。SQLを確認してください。`;
  const units = new Set((column(t, "UNIT") ?? []).filter(Boolean).map(u => String(u).replace(/[µμ]/g, "u").toLowerCase())); return units.size > 1 ? `濃度の単位が${[...units].join("、")}に分かれています。SQLで1つに絞ってください（例：WHERE UNIT = '${column(t, "UNIT").find(Boolean)}'）。` : "";
}
const routes = () => new Set(column(state.input, "ROUTE") ?? []), onlyRoute = v => { const r = routes(); return r.size === 1 && r.has(v); };
const number = id => { const e = $(id); if (e.value === "" || !e.checkValidity()) { e.closest("details")?.setAttribute("open", ""); e.focus(); throw new Error(`「${e.closest("label").firstChild.textContent.trim()}」に正しい数値を入れてください。`); } return Number(e.value); };
// Whether the data are from one dose or from steady state belongs to the data, not to the conditions.
const isSteady = () => state.dataset === "steady" || (state.dataset === "mine" && Boolean(state.mine?.map.steady));
const doseColumn = () => [state.dataset === "mine" ? "DOSE" : "DOSE_MG"].find(n => state.input.names.includes(n));
// With several analytes, the dose belongs to only one of them, and the person says which.
const clearanceFor = () => $("cl-box").hidden ? null : $("cl_analyte").value || null, noClearance = () => !$("cl-box").hidden && !$("cl_analyte").value;
const steadyOf = () => isSteady() ? { tau: number("tau"), at: number("at"), tolerance: number("slack"), predose: $("predose-box").hidden ? "none" : $("predose").value, dose_column: noClearance() ? null : doseColumn() ?? null } : null;
const aucTo = () => $("end_mode").value === "plus" ? number("end") : null;

// The conditions sent to the local calculation. tools/build.R keeps the same defaults for its reference answers.
function specification() {
  const s = { id: "ID", time: "TIME_H", concentration: "CONC", groups: ["STUDYID", "PERIOD", "ANALYTE"].filter(n => state.input.names.includes(n)), time_unit: "h",
    unit_column: state.input.names.includes("UNIT") ? "UNIT" : "", blq_column: state.input.names.includes("BLQ") ? "BLQ" : "", blq: $("blq").value, all_blq_policy: "missing", start: 0, end: null,
    c0_method: $("c0_method").value, auc_method: $("auc_method").value, terminal_method: "none", dosing_context: "single", dose_history_confirmed: true,
    terminal_min_r_squared: .9, terminal_min_span_ratio: 2, aucinf_max_extrap_pct: 20, terminal_qc_action: "withhold" };
  if (isSteady()) return { ...s, dosing_context: "ongoing" };
  if ($("terminal").checked) Object.assign(s, { terminal_method: "auto", terminal_min_r_squared: number("r2"), terminal_min_span_ratio: number("span"), aucinf_max_extrap_pct: number("extrap") });
  // CL/F and Vz/F need an actual extravascular dose, CL and Vz an intravenous one.
  const amount = doseColumn(), outside = ["ORAL", "EXTRAVASCULAR"].find(onlyRoute);
  if ($("terminal").checked && amount && !noClearance() && state.input.names.includes("DOSE_UNIT") && (outside || onlyRoute("INTRAVENOUS BOLUS") || onlyRoute("INTRAVENOUS INFUSION")))
    Object.assign(s, { dose: { amount_column: amount, unit_column: "DOSE_UNIT", basis: "absolute", meaning: "actual_administered", reference: "declared_profile", route_column: "ROUTE", extravascular_values: outside ? [outside] : [] }, derived_parameters: outside ? ["CLFO", "VZFO"] : ["CLO", "VZO"] });
  if ($("end_mode").value === "fixed") { s.end = number("end"); const t = number("tolerance"); if (t > 0) s.end_tolerance_h = t; if ($("aucint").checked) s.include_aucint = true; }
  return s;
}
window.pkSpecification = specification; window.pkAucTo = aucTo; window.pkSteady = steadyOf;
const currentKey = () => JSON.stringify([state.dataset, state.dataset === "mine" ? state.mine.version : 0, state.sql, ...all("#settings section:nth-of-type(2) :is(select,input)").map(e => e.type === "checkbox" ? e.checked : e.value)]);

function table(host, heads, rows, options = {}) {
  const t = document.createElement("table"), hr = t.createTHead().insertRow(), body = t.createTBody();
  for (const h of heads) { const th = document.createElement("th"); th.scope = "col"; const [a, b] = [].concat(h); th.append(a); if (b) { const s = document.createElement("small"); s.textContent = b; th.append(s); } hr.append(th); }
  rows.forEach((r, i) => { const tr = body.insertRow(); r.forEach((v, j) => { const c = j ? tr.insertCell() : tr.appendChild(document.createElement("th")); if (!j) c.scope = "row"; c.textContent = short(v); if (j && typeof v === "string" && v !== "—" && !/^\d+ \/ \d+$/.test(v)) c.className = v === "一致" ? "ok text" : v === "不一致" ? "bad text" : "text"; }); options.row?.(tr, r, i); });
  host.replaceChildren(t); host.hidden = false;
  if (host.classList.contains("scroll")) { host.tabIndex = 0; host.setAttribute("role", "region"); host.setAttribute("aria-label", options.label ?? "表"); }
  return t;
}
function mark() {
  const old = Boolean(state.result) && state.key !== currentKey();
  if (old !== state.old) { state.old = old; paintChart(); }
  $("stale").hidden = !old; $("nca-body").classList.toggle("old", old); $("save-csv").disabled = $("save-spec").disabled = !state.result || old;
}
function paintChart() {
  if (!state.input) return;
  const t = state.input, [id, time, conc, blq, unit] = ["ID", "TIME_H", "CONC", "BLQ", "UNIT"].map(n => column(t, n));
  if (problem(t)) { $("chart").textContent = problem(t); $("chart-note").textContent = ""; $("terminal-note").hidden = true; return; }
  const points = id.map((v, i) => ({ id: v, key: profileOf(t, i), s: stratumOf(t, i), t: time[i], c: conc[i], blq: blq?.[i] === "Y" })).filter(p => p.s === state.stratum);
  const end = $("end_mode").value !== "last" ? Number($("end").value) : 0;
  const fit = state.chosen && state.result && !state.old ? terminalOf(state.chosen) : null;
  $("terminal-note").hidden = !state.result || state.old; $("terminal-note").textContent = state.chosen && !$("terminal-note").hidden ? reasoning(state.chosen) : state.result?.steady ? "被験者を選ぶと、主な値を表示します。" : "被験者を選ぶと、終末相の根拠を表示します。";
  const tau = isSteady() ? Number($("tau").value) : 0, at = Number($("at").value), span = tau > 0 ? { from: at, to: at + tau } : null;
  const starts = state.result && !state.old ? startsOf().filter(s => points.some(p => p.key === s.key)) : [];
  const { hidden } = draw($("chart"), points, { log: state.scale === "log", chosen: state.chosen, end, starts, span, partial: $("end_mode").value === "plus", tall: innerHeight >= 850, unit: unit?.find(Boolean) ?? "", fit: fit?.points ? { ...fit, points: new Set(points.filter(p => p.key === state.chosen && p.c > 0 && p.t >= fit.start && p.t <= fit.end).map(p => p.t)) } : null, onPick: key => pick(key) });
  const count = points.some(p => p.blq);
  $("chart-note").textContent = [span ? `背景に色を付けた範囲（${short(span.from)}〜${short(span.to)} h）が、解析する投与間隔です。` : "", fit?.points ? (state.scale === "log" ? "破線と白丸は、終末相の回帰直線と使った点です。" : "「対数」にすると、終末相の回帰直線を表示します。") : $("terminal-note").hidden ? "線は被験者1例ずつです。線を選ぶと強調します。" : "", starts.some(s => s.key === state.chosen) ? `${short(span?.from ?? 0)} hの白丸と点線は、逆外挿したC0です。` : "", hidden ? `${hidden}点は表示していません（${[count && "BLQ", points.some(p => p.t === null) && "時刻の欠測", points.some(p => p.c === null && !p.blq) && "濃度の欠測", state.scale === "log" && points.some(p => p.c === 0) && "対数で表せない0"].filter(Boolean).join("、")}）。` : ""].join("");
}
// Back-extrapolated starting values, one per profile that has one.
function startsOf() {
  const t = state.result.terminal; if (!t.names.includes("C0_SLOPE")) return []; const d = state.result.data;
  const value = (key, code) => column(d, "AVAL")[column(d, "PARAMCD").findIndex((c, i) => c === code && profileOf(d, i) === key)] ?? null;
  return column(t, "C0_SLOPE").map((slope, i) => { const key = profileOf(t, i); return { key, slope, from: column(t, "C0_FROM_H")[i], to: column(t, "C0_TO_H")[i], value: slope === null ? null : value(key, "C0"), share: value(key, "AUCPBEO"), unit: column(d, "AVALU")[column(d, "PARAMCD").indexOf("C0")] }; }).filter(s => s.value !== null);
}
const valuesOf = id => { const d = state.result.data, [codes, values, units] = ["PARAMCD", "AVAL", "AVALU"].map(n => column(d, n)); return `${id}：` + ["CMAX", "CMIN", "AUCTAU"].map(c => { const i = codes.findIndex((p, k) => p === c && profileOf(d, k) === id); return i < 0 ? "" : `${NAME[c]} ${values[i] === null ? "—" : `${short(values[i])} ${units[i]}`}`; }).filter(Boolean).join("、"); };
function reasoning(id) {
  const s = startsOf().find(s => s.key === id), text = state.result.steady ? valuesOf(id) : terminalOf(id)?.text ?? `${id}の終末相は計算していません。`;
  return s ? `${text}${text.endsWith("。") ? "" : "。"}C0：${short(s.from)}〜${short(s.to)} hの2点から逆外挿して${short(s.value)} ${s.unit}${s.share === null ? "" : `（逆外挿した部分はAUCinfの${short(s.share)}%）`}` : text;
}
function terminalOf(id) {
  const t = state.result.terminal, i = column(t, "ID").findIndex((_, k) => profileOf(t, k) === id); if (i < 0) return null;
  const v = n => column(t, n)[i], issue = v("LZ_ISSUE"); if (v("LZ_N") === null) return $("terminal").checked && issue ? { text: `${id}の終末相：${issue}` } : null;
  const half = Math.LN2 / -v("LZ_SLOPE"), d = state.result.data, used = column(d, "AVAL")[column(d, "ID").findIndex((_, k) => profileOf(d, k) === id && column(d, "PARAMCD")[k] === "LAMZ")] !== null;
  return { points: true, start: v("LZ_START_H"), end: v("LZ_END_H"), slope: v("LZ_SLOPE"), intercept: v("LZ_LOG_INTERCEPT"),
    text: `${id}の終末相：${short(v("LZ_START_H"))}〜${short(v("LZ_END_H"))} hの${v("LZ_N")}点、R² ${v("LZ_R2").toFixed(4)}、区間幅は半減期の${v("LZ_SPAN").toFixed(1)}倍、t½ ${short(half)} h${used ? "" : `。採用していません（${issue.replace("、AUClastを計算できません", "").replace("ため要確認です", "ためです")}）`}` };
}
function listSubjects() {
  const here = [...state.keys].filter(([, v]) => v.stratum === state.stratum);
  $("subject").replaceChildren(new Option("なし", ""), ...here.map(([key, v]) => new Option(v.id, key)));
  if (!here.some(([key]) => key === state.chosen)) state.chosen = ""; $("subject").value = state.chosen; $("stratum").value = state.stratum;
}
function explain() {
  all("tr.why").forEach(r => r.remove()); const row = all("tr.pick").find(r => r.dataset.id === state.chosen); if (!row || state.old) return;
  // On a phone the chart is off screen, so the reasoning opens under the chosen row.
  const tr = document.createElement("tr"), td = tr.insertCell(), box = document.createElement("div"), go = document.createElement("button"); tr.className = "why"; td.colSpan = row.cells.length;
  go.type = "button"; go.textContent = "図を見る"; go.onclick = () => $("chart-section").scrollIntoView(); box.append(reasoning(state.chosen), go); td.append(box); row.after(tr);
}
function pick(key) { state.chosen = key; if (key && state.keys.get(key) && state.keys.get(key).stratum !== state.stratum) { state.stratum = state.keys.get(key).stratum; listSubjects(); } $("subject").value = key; all("tr.pick").forEach(r => r.classList.toggle("on", r.dataset.id === key)); all("tr.pick").forEach(r => r.querySelector("button").setAttribute("aria-pressed", r.dataset.id === key)); paintChart(); explain(); }
async function loadInput() {
  state.input = await runSql(state.sql);
  // Earlier results may lack the keys of the new table, so stop drawing them before anything else.
  if (state.result && state.key !== currentKey()) state.old = true;
  const t = state.input, ids = column(t, "ID") ?? [], rows = t.columns[0]?.length ?? 0;
  state.vary = Object.keys(GROUPS).filter(g => t.names.includes(g) && new Set(column(t, g)).size > 1);
  state.keys = new Map(ids.map((id, i) => [profileOf(t, i), { id, stratum: stratumOf(t, i) }]).filter(([, v]) => v.id !== null).sort((a, b) => a[0] < b[0] ? -1 : a[0] > b[0] ? 1 : 0));
  const strata = [...new Set([...state.keys.values()].map(v => v.stratum))].sort(); if (!strata.includes(state.stratum)) state.stratum = strata[0] ?? "";
  $("stratum").replaceChildren(...strata.map(s => new Option(s, s))); $("stratum-box").hidden = strata.length < 2; listSubjects();
  const changed = state.sql.replace(/\s+/g, " ").trim() !== DEFAULT_SQL.replace(/\s+/g, " "); state.changed = changed;
  $("sql-state").hidden = !changed; $("sql-state").textContent = `SQLで加工したデータを使用中：${ids.length ? new Set(ids).size + "例・" : ""}${rows}行`;
  document.querySelector("#sql-box summary").textContent = changed ? "SQLで加工する（適用中）" : "SQLで加工する（任意）";
  $("input-title").textContent = `入力データ（${rows}行・${state.input.names.length}列）`;
  $("input-note").hidden = rows <= 500; $("input-note").textContent = `先頭の500行を表示しています（全${rows.toLocaleString()}行）。図とNCAには全行を使います。`;
  table($("input-table"), state.input.names, state.input.columns[0].slice(0, 500).map((_, i) => state.input.columns.map(c => c[i])));
  all("[data-sql]").forEach(b => b.hidden = b.dataset.sql.includes("SEX") ? !state.input.names.includes("SEX") : b.dataset.sql.includes("1000") && !(column(state.input, "UNIT") ?? []).every(u => u === "ng/mL"));
  const analytes = [...new Set(column(t, "ANALYTE") ?? [])].filter(v => v !== null).map(String).sort(), was = $("cl_analyte").value;
  $("cl_analyte").replaceChildren(new Option("計算しない", ""), ...analytes.map(a => new Option(a, a))); $("cl_analyte").value = analytes.includes(was) ? was : ""; $("cl-box").hidden = analytes.length < 2 || !doseColumn();
  limitC0(); paintChart(); mark();
}
// A run waits for this, so results never pair one table with another table's SQL.
const loading = work => state.loading = work.catch(() => {}).then(() => {});
async function applySql(text) {
  const before = state.sql; $("sql-error").hidden = true; $("apply-sql").disabled = true;
  try { state.sql = text; await loadInput(); } catch (e) { state.sql = before; $("sql-error").textContent = message(e); $("sql-error").hidden = false; } finally { $("apply-sql").disabled = false; }
}
// Which starting values make sense follows from the route in the data, also after SQL has narrowed it.
function limitC0() {
  const bolus = onlyRoute("INTRAVENOUS BOLUS"), select = $("c0_method"); select.options[1].disabled = isSteady() || routes().has("INTRAVENOUS BOLUS"); select.options[2].disabled = !bolus;
  $("c0-box").hidden = isSteady() && !bolus; $("predose-box").hidden = bolus;
  $("c0-note").hidden = !bolus; state.c0 = bolus ? "backextrap" : "none"; if (select.selectedOptions[0].disabled) select.value = state.c0;
}
// A list that has no choices yet has index -1, which is also untouched.
const untouched = () => conditions().every(e => e.type === "checkbox" ? e.checked === e.defaultChecked : e.id === "c0_method" ? e.value === state.c0 : e.tagName === "SELECT" ? e.selectedIndex <= 0 : e.value === e.defaultValue);
const conditions = () => all("#settings section:nth-of-type(2) :is(select,input)");
function resetConditions() {
  // Conditions chosen for one dataset can be wrong for the next, so each starts from the defaults.
  for (const e of conditions()) e.type === "checkbox" ? e.checked = e.defaultChecked : e.id === "c0_method" ? e.value = state.c0 : e.tagName === "SELECT" ? e.selectedIndex = 0 : e.value = e.defaultValue;
  sync();
}
async function choose(name) {
  const same = untouched();
  state.dataset = name; state.sql = DEFAULT_SQL; $("sql").value = DEFAULT_SQL; $("sql-error").hidden = true; await openTable(name); $("tau").defaultValue = name === "steady" ? "12" : name === "mine" ? state.mine.map.tau ?? "" : ""; $("at").defaultValue = name === "mine" ? state.mine.map.at ?? "0" : "0"; await loadInput(); resetConditions(); $("reset-note").hidden = same; }

function hintScroll(box) { if (box.scrollWidth <= box.clientWidth + 1) return; const p = document.createElement("p"); p.className = "hint"; p.textContent = "右へスクロールすると、残りの項目が見られます。"; box.before(p); }
function paintResult(r) {
  const d = r.data, [ids, codes, values, units] = ["ID", "PARAMCD", "AVAL", "AVALU"].map(n => column(d, n)), order = [...new Set(codes)].sort((a, b) => ORDER.indexOf(a) - ORDER.indexOf(b));
  const cut = column(d, "NCA_END_H")[codes.indexOf("AUCINT")], NAMES = { ...NAME, AUCINT: `AUC0–${short(cut)}` }, group = new Map();
  const wide = new Map(); ids.forEach((_, i) => { const id = profileOf(d, i); group.set(id, stratumOf(d, i)); if (!wide.has(id)) wide.set(id, {}); wide.get(id)[codes[i]] = values[i]; });
  const unit = Object.fromEntries(codes.map((c, i) => [c, units[i]])), heads = order.map(c => [NAMES[c] ?? c, unit[c]]), each = state.vary.length ? "件" : "例";
  const body = $("nca-body"); body.replaceChildren();
  const add = (tag, text, cls) => { const e = document.createElement(tag); if (text) e.textContent = text; if (cls) e.className = cls; body.append(e); return e; };
  const used = document.createElement("p"); used.className = "used"; used.textContent = "使った条件：" + r.used; body.append(used);
  const keys = ["ID", ...Object.keys(GROUPS)].filter(n => d.names.includes(n)), byLine = new Map(ids.map((_, i) => [keys.map(n => `${n}=${column(d, n)[i]}`).join(" / "), profileOf(d, i)]));
  const notes = new Map(); column(r.notes, "TEXT").forEach((text, i) => { const id = byLine.get(column(r.notes, "PROFILE")[i]) ?? column(r.notes, "ID")[i]; if (!notes.has(text)) notes.set(text, []); if (id) notes.get(text).push(id); });
  // Unnamed lines only repeat the subject-level ones, and "no AUCinf" follows from "no AUClast".
  if ([...notes.values()].some(who => who.length)) for (const [text, who] of [...notes]) if (!who.length || text.endsWith("AUClastを計算できません") || /^(CLFO・VZFO|CLO・VZO)：採用可能な/.test(text)) notes.delete(text);
  const noStart = [...notes.keys()].some(text => text.includes("解析開始時点の濃度がありません"));
  const people = who => who.length === wide.size && who.length > 1 ? (each === "例" ? "全例：" : "すべて：") : who.length > 4 ? `${wide.size}${each}中${who.length}${each}：` : who.length ? who.join("、") + "：" : "";
  const middle = column(r.between, "ID"), zeroed = middle.length > 0 && r.spec.blq === "zero", points = notes.size + (zeroed ? 1 : 0); r.points = points;
  if (points) { const box = add("details", "", "notice"), title = document.createElement("summary"), list = document.createElement("ul"); title.textContent = `確認が必要な点：${points}件`; box.append(title, list); box.open = zeroed;
    if (zeroed) { const li = document.createElement("li"); li.textContent = `${middle.map((_, i) => `${profileOf(r.between, i)}の${short(column(r.between, "TIME_H")[i])} h`).join("、")}は、前後が定量値のBLQです。0として計算したため、AUCが低く出るおそれがあります。投与前だけを0にするには、BLQを「除外する」、投与時の濃度を「0とする」にしてください。`; list.append(li); }
    for (const [text, who] of notes) { const li = document.createElement("li"); li.title = who.join("、"); li.textContent = people(who) + text.replace("。投与基準から解析する場合はC0補完方針を選択してください", "").replace(/\b(CMAX|TMAX|AUCLST|AUCINT|LAMZHL|LAMZ|AUCIFO|AUCPEO|AUCPBEO|CLFO|VZFO|CLO|VZO|AUCTAU|CMIN|CAVG|FLUCP|CLFTAU|CLTAU)\b/g, c => c === "AUCPEO" ? "AUCinfの外挿率" : NAMES[c]); list.append(li); } }
  if (noStart) add("p", onlyRoute("INTRAVENOUS BOLUS") ? "静注ボーラスでは、「投与時の濃度（C0）がないとき」を「最初の2点から逆外挿する」にするとAUCを計算できます。" : r.steady ? "投与直前の濃度がない被験者は、AUCtauを計算できません。投与間隔の終わりに採血があれば、「投与直前の採血がないとき」で代用を選べます。" : "投与前の濃度を0とみなしてよい場合は、「投与時の濃度（C0）がないとき」を「0とする」にすると計算できます。", "notice");
  const gap = column(r.gaps, "AFTER"); if (gap.length) { const need = Math.ceil(Number(((Math.max(...gap) - Number($("end").value)) * 100).toFixed(6))) / 100; add("p", `終了直後の採血も含めるには、終了後の許容幅を${need} h以上にします。試験で決めた採血の許容時間に合わせてください。`, "notice"); }
  add("h3", "被験者ごとの値"); table(add("div", "", "scroll"), [state.vary.length ? "ID（解析単位）" : "ID", ...heads], [...wide].map(([id, v]) => [id, ...order.map(c => v[c] ?? "—")]), { label: "被験者ごとの値", row: (tr, row) => { const b = document.createElement("button"); b.type = "button"; b.textContent = row[0]; b.setAttribute("aria-pressed", row[0] === state.chosen); tr.cells[0].replaceChildren(b); tr.className = "pick"; tr.dataset.id = row[0]; tr.classList.toggle("on", row[0] === state.chosen); tr.onclick = () => pick(state.chosen === row[0] ? "" : row[0]); } });
  add("p", r.steady ? "「—」は計算できない値です。AUCtauは投与直前から投与間隔の終わりまでのAUC、CavgはAUCtau/投与間隔、変動率は（Cmax−Cmin）/Cavg、CL（CL/F）は1回の投与量/AUCtauです。" : "「—」は計算できないか、採用基準を満たさない値です。IDを選ぶと、図で強調し、終末相の根拠を表示します。", "hint");
  const lz = r.terminal, fits = r.spec.terminal_method === "none" ? [] : column(lz, "ID").map((_, i) => { const v = n => column(lz, n)[i], id = profileOf(lz, i), none = v("LZ_N") === null, taken = (wide.get(id)?.LAMZ ?? null) !== null;
    return [id, v("LZ_N") ?? "—", v("LZ_START_H") ?? "—", v("LZ_END_H") ?? "—", none ? "—" : v("LZ_R2").toFixed(4), none ? "—" : v("LZ_ADJ_R2").toFixed(4), none ? "—" : v("LZ_SPAN").toFixed(1), none ? "—" : Math.LN2 / -v("LZ_SLOPE"), taken ? "採用" : none ? "計算不可" : "不採用"]; });
  if (fits.length) { const few = fits.filter(f => f[1] === 3).length, box = add("details"), title = document.createElement("summary"), host = document.createElement("div"); host.className = "scroll"; host.id = "fits";
    title.textContent = `終末相の根拠の一覧${few ? `（3点だけで計算：${few}${each}）` : ""}`; box.append(title, host);
    table(host, ["ID", "点数", ["開始", "h"], ["終了", "h"], "R²", ["R²", "自由度調整済み"], ["区間幅", "半減期の倍数"], ["t½", "h"], "判定"], fits, { label: "終末相の根拠の一覧" }); box.ontoggle = () => { if (box.open && !box.querySelector(".hint")) hintScroll(host); }; }
  const s = r.summary, stats = ["N", "平均", "SD", "算術CV%", "幾何平均", "幾何CV%", "中央値", "最小", "最大"];
  for (const stratum of new Set(group.values())) { const label = stratum ? `要約：${stratum}` : "要約", total = [...group.values()].filter(v => v === stratum).length; add("h3", label);
    table(add("div", "", "scroll"), ["項目", ...heads], stats.map(n => [n === "N" ? "例数" : n, ...order.map(c => { const v = column(s, n)[column(s, "PARAMCD").findIndex((p, i) => p === c && (!stratum || stratumOf(s, i) === stratum))]; return n === "N" ? `${v ?? 0} / ${total}` : v ?? "—"; })]), { label }); }
  const left = new Map(); for (const c of order) { const who = [...wide].filter(([, v]) => v[c] === null).map(([id]) => id); if (who.length) { const k = who.length === wide.size ? (each === "例" ? "全例" : "すべて") : who.join("、"); left.set(k, [...(left.get(k) ?? []), NAMES[c] ?? c]); } }
  if (left.size) add("p", "要約に含まれない被験者：" + [...left].map(([who, what]) => `${who}（${what.join("、")}）`).join("／"), "hint");
  body.querySelectorAll(".scroll").forEach(hintScroll);
  add("p", "表は有効数字4桁です。CSVには計算したままの値と、使った条件、解析区間、除外理由を含む全列を出力します。Tmaxは平均を計算しません。", "hint");
}
function rulesOf(spec, to, steady) {
  const off = spec.terminal_method === "none", pickText = id => $(id).selectedOptions[0].textContent, people = new Set(column(state.input, "ID")).size;
  return { text: [`${DATA[state.dataset][0]}${state.changed ? "（SQLで加工）" : ""} ${people}例`, `AUC ${spec.auc_method === "linear" ? "線形" : "上昇線形・下降対数"}`, steady ? `定常状態の1投与間隔（${steady.at} hの投与から${steady.tau} h、許容幅${steady.tolerance} h）` : spec.end === null ? "最終観測まで" + (to ? `＋0〜${to} hのAUC` : "") : `${spec.end} hで打ち切り（許容幅${spec.end_tolerance_h ?? 0} h）`,
      steady && $("c0-box").hidden ? (steady.predose === "end" ? "投与直前の採血がなければ終わりの濃度で代用" : "投与直前の採血は代用しない") : `C0は${spec.c0_method === "backextrap" ? "最初の2点から逆外挿" : pickText("c0_method")}`, `BLQは${pickText("blq")}`, steady ? "" : off ? "終末相なし" : `終末相 R² ${spec.terminal_min_r_squared}以上・半減期の${spec.terminal_min_span_ratio}倍以上・外挿${spec.aucinf_max_extrap_pct}%以下`, $("cl-box").hidden ? "" : clearanceFor() ? `CLは${clearanceFor()}だけ` : "CLは計算しない"].filter(Boolean).join("、"),
    csv: { COND_DATASET: state.dataset === "mine" ? state.mine.file.name : state.dataset, COND_SQL: state.changed ? state.sql.replace(/\s+/g, " ").trim() : "", COND_C0: spec.c0_method, COND_BLQ: spec.blq, COND_DOSING: steady ? "steady_state" : "single", COND_TAU_H: steady?.tau ?? "", COND_DOSE_TIME_H: steady?.at ?? "", COND_PREDOSE: steady?.predose ?? "", COND_CL_ANALYTE: clearanceFor() ?? "", COND_END_TOLERANCE_H: steady?.tolerance ?? spec.end_tolerance_h ?? 0, COND_AUC_TO_H: to ?? "",
      COND_TERMINAL: spec.terminal_method, COND_MIN_R2: off ? "" : spec.terminal_min_r_squared, COND_MIN_SPAN: off ? "" : spec.terminal_min_span_ratio, COND_MAX_EXTRAP_PCT: off ? "" : spec.aucinf_max_extrap_pct } };
}
let rReady;
// Other columns stay available to SQL, but must not reach the calculation, where some names carry meaning.
const narrow = t => { const keep = t.names.map((n, i) => i).filter(i => CANONICAL.includes(t.names[i])); return { names: keep.map(i => t.names[i]), types: keep.map(i => t.types[i]), columns: keep.map(i => t.columns[i]) }; };
$("run").onclick = async () => {
  if (state.busy) return; await state.loading; if (state.busy) return; let spec, to, steady, clearance, rules;
  const wrong = e => { $("run-note").className = "error"; $("run-note").textContent = e.message; };
  const read = () => { if (!state.input) throw new Error("データを準備しています。少し待ってからもう一度押してください。");
    if (problem(state.input)) throw new Error(problem(state.input)); spec = specification(); to = isSteady() ? null : aucTo(); steady = steadyOf(); clearance = clearanceFor(); const wrongDose = steady && state.dataset === "mine" ? intervalProblem(state.mine.given, new Set(column(state.input, "ID").map(String)), steady) : ""; if (wrongDose) throw new Error(wrongDose); rules = rulesOf(spec, to, steady); };
  const lock = on => { state.busy = on; $("run").setAttribute("aria-disabled", on); }, freeze = on => all("#settings section").forEach(s => s.inert = on);
  try { read(); } catch (e) { return wrong(e); }
  // While R is still loading the controls stay usable; the values are read again when it is ready.
  lock(true); $("run-note").className = "hint"; $("run-note").textContent = report.versions?.R ? "計算しています" : "計算の準備が終わりしだい実行します";
  try { await rReady; await state.loading; read(); } catch (e) { lock(false); return wrong(new Error(message(e))); }
  freeze(true); $("run-note").textContent = "計算しています";
  const key = currentKey(), input = state.input, dataset = state.dataset, sql = state.sql, t = performance.now();
  try { const r = await runNca(dataset === "mine" ? narrow(input) : input, spec, to, rules.csv, steady, clearance); state.result = { ...r, steady, clearance, dataset, source: dataset === "mine" ? { file: state.mine.file.name, columns: state.mine.map } : undefined, sql, spec, to, used: rules.text, at: new Date() }; state.key = key; state.old = false; paintResult(state.result); mark(); paintChart(); explain(); $("reset-note").hidden = true; const points = state.result.points; $("run-note").textContent = `計算しました（${((performance.now() - t) / 1000).toFixed(1)}秒）${points ? `。確認が必要な点が${points}件あります` : ""}`;
    const chart = $("chart-section"), stuck = getComputedStyle(chart).position === "sticky"; document.documentElement.style.scrollPaddingTop = stuck ? chart.offsetHeight + 10 + "px" : "";
    $("nca-section").scrollIntoView({ block: "start" }); }
  catch (e) { report.errors.push(message(e)); $("run-note").className = "error"; $("run-note").textContent = "計算できませんでした。" + message(e); }
  finally { freeze(false); lock(false); }
};
function save(name, text, type) { const a = document.createElement("a"); a.href = URL.createObjectURL(new Blob([text], { type })); a.download = name; a.click(); setTimeout(() => URL.revokeObjectURL(a.href), 5000); }
const fileName = () => { const d = state.result.at, two = n => String(n).padStart(2, "0"); return `nca_${state.result.dataset === "mine" ? "file" : state.result.dataset}_${d.getFullYear()}${two(d.getMonth() + 1)}${two(d.getDate())}-${two(d.getHours())}${two(d.getMinutes())}${two(d.getSeconds())}`; };
$("save-csv").onclick = () => save(`${fileName()}.csv`, state.result.csv + "\n", "text/csv;charset=utf-8");
$("save-spec").onclick = () => save(`${fileName()}_conditions.json`, JSON.stringify({ dataset: state.result.dataset, source: state.result.source, sql: state.result.sql, specification: state.result.spec, additional_auc_to_h: state.result.to, steady_state: state.result.steady ?? undefined, clearance_analyte: state.result.clearance ?? undefined, versions: report.versions }, null, 2), "application/json");

function compare(actual, reference) {
  const want = restore(reference), out = { cells: 0, exact: 0, max: 0, wrong: 0, first: "" }, bad = text => { out.wrong++; out.first ||= text; };
  if (JSON.stringify(actual.names) !== JSON.stringify(want.names)) { bad("列名が違います"); return out; }
  want.columns.forEach((c, j) => { if (c.length !== actual.columns[j].length) return bad("行数が違います");
    c.forEach((w, i) => { let a = actual.columns[j][i]; out.cells++; if (want.types[j] === "logical" && a !== null) a = String(a).toUpperCase();
      if (a === w) { out.exact++; return; }
      if (typeof a === "number" && typeof w === "number") { const d = Math.abs(a - w) / Math.max(Math.abs(w), Number.MIN_VALUE); out.max = Math.max(out.max, d); if (d <= 1e-12) return; }
      bad(`${want.names[j]} ${i + 1}行目：${a} ≠ ${w}`); }); });
  return out;
}
$("check").onclick = async () => {
  $("check").disabled = true; $("check-note").textContent = "照合しています"; const rows = [], checks = report.checks = [];
  try { await rReady; const expected = await fetch("data/expected.json", { cache: "no-cache" }).then(r => r.json());
    const add = (kind, name, parts) => { const c = parts.reduce((a, b) => ({ cells: a.cells + b.cells, exact: a.exact + b.exact, max: Math.max(a.max, b.max), wrong: a.wrong + b.wrong, first: a.first || b.first })); checks.push({ kind, name, ...c }); rows.push([kind, name, c.wrong ? "不一致" : "一致", `${c.exact.toLocaleString()} / ${c.cells.toLocaleString()}`, c.max ? c.max.toExponential(1) : "0", c.first]); };
    for (const q of expected.sql) add("SQL", q.sql.length > 56 ? q.sql.slice(0, 56) + "…" : q.sql, [compare(await runSql(q.sql), q.answer)]);
    for (const c of expected.nca) { const r = await runNca(await runSql(`SELECT * FROM ${c.data}`), c.spec, c.auc_to ?? null, {}, c.steady ?? null, c.clearance ?? null); add("NCA", c.name, Object.entries(c.answer).map(([k, v]) => compare(r[k], v))); }
    table($("check-table"), ["種類", "内容", "判定", "完全に同じ値", "最大の相対差", "違い"], rows); $("check-note").textContent = `${checks.filter(c => !c.wrong).length} / ${checks.length}件が一致しました`; }
  catch (e) { report.errors.push(message(e)); $("check-note").textContent = "照合できませんでした。" + message(e); } finally { $("check").disabled = false; }
};

// ---- The person's own file: read, assign columns, then use it like the built-in data.
const FIELDS = [["h", "必ず必要な項目"], ["id", "被験者ID"], ["time", "投与からの経過時間"], ["time_unit", "時間の単位"], ["conc", "濃度"], ["unit", "濃度の単位"], ["h", "BLQと除く行"], ["blq", "BLQの列（Y/N、または「BLQ」と書かれた列）"], ["skip", "計算に使わない行の印（MDV、EVIDなど）"],
  ["h", "投与（CL、Vz、C0の逆外挿に使います）"], ["dose", "投与量（1回量）"], ["dose_unit", "投与量の単位"], ["route", "投与経路"], ["h", "分けて計算する項目"], ["study", "試験"], ["period", "投与期"], ["analyte", "測定対象"]];
let draft = null;
const fileNote = (text, bad = false) => { $("file-note").hidden = !text; $("file-note").textContent = text; $("file-note").className = bad ? "error" : "hint"; };
async function readFile(f) {
  const kind = f.name.toLowerCase().match(/\.(csv|tsv|txt|xpt|sas7bdat)$/)?.[1]; if (!kind) throw new Error("CSV、XPT、SAS7BDATのファイルを選んでください。");
  if (!f.size) throw new Error("ファイルが空です。"); if (f.size > MAX_BYTES) throw new Error(`ファイルが大きすぎます（${(f.size / 1048576).toFixed(1)} MB）。20 MBまで読めます。`);
  const bytes = new Uint8Array(await f.arrayBuffer());
  if (kind !== "xpt" && kind !== "sas7bdat") return { ...parseCsv(decode(bytes)), name: f.name };
  fileNote(report.versions?.haven ? "読み込んでいます" : "SASファイルを読む部品を準備しています（初回は約3 MB）"); await rReady;
  try { const { version, ...t } = await readSas(bytes, kind); report.versions.haven = version; return { ...checked(t), name: f.name }; }
  catch (e) { const m = message(e); throw new Error(/[ぁ-ん]/.test(m) ? m : `${kind.toUpperCase()}ファイルとして読めません。ファイルが壊れていないか確認してください。`); }
}
function control(role, label) {
  const { file, map } = draft, box = document.createElement("label"), select = document.createElement("select"), eg = document.createElement("small"); select.id = "map-" + role; box.append(label, select);
  const columns = () => file.names.map((n, i) => new Option(file.labels[i] ? `${n}（${file.labels[i]}）` : n, n)), must = ["id", "time", "conc"].includes(role);
  if (role === "time_unit") select.append(new Option("選んでください", ""), new Option("時間（h）", "h"), new Option("分", "min"), new Option("日", "day"));
  else if (role === "unit" || role === "dose_unit") select.append(new Option("列を使わず入力する", ""), ...columns());
  else if (role === "route") { const same = document.createElement("optgroup"), own = document.createElement("optgroup"); same.label = "全員同じ"; own.label = "列から"; same.append(...Object.entries(ROUTES).map(([v, t]) => new Option(t, "=" + v))); own.append(...columns()); select.append(new Option("指定しない", ""), same, own); }
  else select.append(new Option(must ? "選んでください" : "なし", ""), ...columns());
  select.value = map[role]; const show = () => { const c = file.columns[file.names.indexOf(select.value)]; eg.textContent = c ? "例：" + [...new Set(c.filter(v => v !== null))].slice(0, 4).map(short).join("、") : ""; if (typed) typed.hidden = select.value !== ""; };
  let typed; if (role === "unit" || role === "dose_unit") { typed = document.createElement("input"); typed.type = "text"; typed.id = `map-${role}_text`; typed.placeholder = role === "unit" ? "例：ng/mL" : "例：mg"; typed.setAttribute("aria-label", label + "を入力"); typed.value = map[role + "_text"]; typed.oninput = () => { map[role + "_text"] = typed.value; review(); }; box.append(typed); }
  box.append(eg); show(); select.onchange = () => { map[role] = select.value; if (role === "route") map.routes = {}; show(); review(); }; return box;
}
function review() {
  const { file, map } = draft, r = draft.ready = normalise(file, map), host = $("map-report"), notes = (title, list, cls) => { if (!list.length) return; const d = document.createElement("div"), ul = document.createElement("ul"); d.className = "notice " + cls; d.append(title, ul); for (const t of list) { const li = document.createElement("li"); li.textContent = t; ul.append(li); } host.append(d); };
  all("#map-fields .kind").forEach(e => e.remove());
  // "IV" alone does not say bolus or infusion, and the answer decides how C0 is found.
  for (const kind of [...(r.routes ?? [])].reverse()) { const box = document.createElement("label"), s = document.createElement("select"); box.className = "kind"; box.append(`経路「${kind}」の種類`, s); s.append(new Option("選んでください", ""), ...Object.entries(ROUTES).map(([v, t]) => new Option(t, v))); s.value = map.routes[kind] ?? routeOf(kind); s.onchange = () => { map.routes[kind] = s.value; review(); all("#map-fields .kind select").find(e => e.dataset.kind === kind)?.focus(); }; s.dataset.kind = kind; $("map-route").closest("label").after(box); }
  host.replaceChildren(); notes("直す必要がある点", r.errors, "stop"); notes("確認してほしい点", r.notices, ""); if (!r.errors.length) { const p = document.createElement("p"); p.className = "applied"; p.textContent = "読み取った内容：" + r.summary; host.append(p); }
  const hint = draft.hint = r.given?.length ? suggestInterval(r.given, r.hours ?? []) : null, options = list => list.map(v => { const o = document.createElement("option"); o.value = v; return o; });
  $("tau-list").replaceChildren(...options(hint ? [hint.tau] : [])); $("at-list").replaceChildren(...options(hint?.times ?? []));
  if (hint && map.steady && !$("map-tau").value) { $("map-tau").value = hint.tau; $("map-at").value = hint.at; }
  $("map-doses").textContent = hint ? `投与の行から、${hint.tau} hごとの投与とみて候補を入れました。投与の時刻：${hint.times.length > 8 ? `${hint.times.slice(0, 2).join("、")}、…、${hint.times.slice(-4).join("、")}` : hint.times.join("、")} h。` : "";
  $("map-error").hidden = true;
}
const kinds = () => all("[name=map-kind]");
kinds().forEach(e => e.onchange = () => { draft.map.steady = e.value === "steady"; $("map-steady").hidden = !draft.map.steady; review(); });
function openMapping(file, map) {
  draft = { file, map }; $("map-file").textContent = `${file.name}（${file.columns[0].length.toLocaleString()}行・${file.names.length}列）`; kinds().forEach(e => e.checked = map.steady !== undefined && (e.value === "steady") === map.steady); $("map-steady").hidden = !map.steady; $("map-tau").value = map.tau ?? ""; $("map-at").value = map.at ?? "0";
  $("map-fields").replaceChildren(...FIELDS.map(([role, label]) => { if (role !== "h") return control(role, label); const h = document.createElement("h3"); h.textContent = label; return h; }));
  $("map-section").hidden = false; review(); table($("map-preview"), file.names, file.columns[0].slice(0, 5).map((_, i) => file.columns.map(c => c[i])), { label: "ファイルの先頭" }); $("map-section").scrollIntoView({ block: "start" }); $("map-title").focus({ preventScroll: true });
}
const closeMapping = () => { draft = null; $("map-section").hidden = true; };
$("open-file").onclick = () => $("file").click();
let reading = 0;
$("file").onchange = async () => {
  const f = $("file").files[0]; $("file").value = ""; if (!f) return; const turn = ++reading; closeMapping(); fileNote("読み込んでいます"); $("open-file").disabled = true;
  try { const file = await readFile(f); if (turn === reading) { fileNote(""); openMapping(file, guess(file)); } } catch (e) { fileNote("読み込めませんでした。" + message(e), true); } finally { $("open-file").disabled = false; }
};
$("edit-map").onclick = () => { const map = structuredClone(state.mine.map); if (map.steady && state.dataset === "mine") { map.tau = $("tau").value; map.at = $("at").value; } openMapping(state.mine.file, map); };
$("map-cancel").onclick = () => { closeMapping(); $("open-file").focus(); };
$("map-apply").onclick = async () => {
  const fail = text => { $("map-error").textContent = text; $("map-error").hidden = false; }, { file, map, ready } = draft;
  if (ready.errors.length) return fail("「直す必要がある点」を直してから押してください。"); if (!kinds().some(e => e.checked)) { kinds()[0].focus(); return fail("「投与のしかた」を確かめて選んでください。"); }
  if (map.steady) { for (const id of ["map-tau", "map-at"]) if ($(id).value === "" || !$(id).checkValidity()) { $(id).focus(); return fail(`「${id === "map-tau" ? "投与間隔" : "解析する投与の時刻"}」に正しい数値を入れてください。`); } map.tau = $("map-tau").value; map.at = $("map-at").value; const given = ready.given ?? [], entry = { tau: Number(map.tau), at: Number(map.at) }, ids = [...new Set(given.map(e => e.id))];
    // Here only an entry that fits nobody is stopped; a few subjects can still be left out by SQL before the run.
    if (ids.length && ids.every(id => intervalProblem(given, new Set([id]), entry))) return fail(intervalProblem(given, new Set(ids), entry).replace("一部の被験者だけなら、SQLで除けます。", "")); }
  if (state.busy) return fail("計算が終わってから押してください。"); $("map-apply").disabled = true;
  try { let failed; await loading((async () => { try { await loadTable("mine", ready.table); state.mine = { file, given: ready.given ?? [], map: structuredClone(map), version: (state.mine?.version ?? 0) + 1 }; DATA.mine = [file.name, `${ready.counts.subjects}例、${ready.counts.rows.toLocaleString()}行。読み込んだファイル`];
      $("datasets").querySelector("[value=mine]")?.closest("label").remove(); addChoice("mine", true); state.stratum = ""; state.chosen = ""; await choose("mine"); } catch (e) { failed = e; } })()); if (failed) throw failed;
    $("edit-map").hidden = false; closeMapping(); $("run-note").className = "hint"; $("run-note").textContent = "条件を確かめて「NCAを実行」を押してください。"; $("chart-section").scrollIntoView({ block: "start" }); $("run").focus({ preventScroll: true }); }
  catch (e) { report.errors.push(message(e)); fail("使えませんでした。" + message(e)); } finally { $("map-apply").disabled = false; }
};
function addChoice(k, on = false) { const [title, note] = DATA[k], l = document.createElement("label"), i = document.createElement("input"), s = document.createElement("small"); Object.assign(i, { type: "radio", name: "dataset", value: k, checked: on || k === "oral", disabled: !on }); s.textContent = note; l.append(i, title, s); $("datasets").append(l); i.onchange = () => loading(choose(k)); }
Object.keys(DATA).forEach(k => addChoice(k));
$("reset-conditions").onclick = () => { resetConditions(); $("reset-note").hidden = true; $("run-note").className = "hint"; $("run-note").textContent = "条件を初期値に戻しました。"; };
$("sql").value = DEFAULT_SQL; $("apply-sql").onclick = () => loading(applySql($("sql").value)); $("reset-sql").onclick = () => { $("sql").value = DEFAULT_SQL; if (state.input) loading(applySql(DEFAULT_SQL)); };
all("[data-sql]").forEach(b => b.onclick = () => { $("sql").value = b.dataset.sql; if (state.input) loading(applySql(b.dataset.sql)); });
const sync = () => { const mode = $("end_mode").value, steady = isSteady(); $("steady-fields").hidden = !steady; all(".single").forEach(e => e.hidden = steady); $("end-fields").hidden = mode === "last"; all(".cut").forEach(e => e.hidden = mode !== "fixed");
  $("end-note").textContent = mode === "fixed" ? "t½とAUCinfも、この時刻までの採血だけで計算します。" : "t½やAUCinfは全採血で計算し、0 hからこの時刻までのAUCを加えます。"; $("terminal-box").hidden = steady || !$("terminal").checked; paintChart(); mark(); };
$("settings").addEventListener("input", e => { if (!e.target.closest("#sql-box,#datasets")) sync(); }); $("subject").onchange = e => pick(e.target.value); $("stratum").onchange = e => { state.stratum = e.target.value; listSubjects(); pick(state.chosen); };
all("[data-scale]").forEach(b => b.onclick = () => { state.scale = b.dataset.scale; all("[data-scale]").forEach(x => x.setAttribute("aria-pressed", x === b)); paintChart(); });
let width = 0; new ResizeObserver(([e]) => { if (Math.abs(e.contentRect.width - width) > 1) { width = e.contentRect.width; paintChart(); } }).observe($("chart"));
const status = (text, cls = "") => { $("status").textContent = text; $("status").className = "status " + cls; };
sync();
rReady = startR(text => status(text + "（初回は約50 MBを読み込みます）")).then(v => { report.versions = { ...report.versions, ...v }; report.times.r = (performance.now() - began) / 1000; });
rReady.catch(() => {});
try {
  const tables = await fetch("data/tables.json", { cache: "no-cache" }).then(r => r.json());
  const duck = await startDuck(tables); report.times.duckdb = (performance.now() - began) / 1000;
  all("#datasets input").forEach(i => i.disabled = false); $("apply-sql").disabled = $("open-file").disabled = false; await choose("oral"); report.times.firstView = (performance.now() - began) / 1000;
  await rReady; report.versions.DuckDB = duck; status("計算できます", "ready"); $("check").disabled = false;
  $("versions").textContent = `R ${report.versions.R}、PKNCA ${report.versions.PKNCA}、DuckDB ${duck}`;
} catch (e) { report.errors.push(message(e)); status("読み込めませんでした。通信を確かめて、ページを再読み込みしてください。", "failed"); }
report.ready = true;
