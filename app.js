import { startDuck, openTable, runSql, startR, runNca } from "./engine.js";
import { draw, short } from "./chart.js";
const $ = id => document.getElementById(id), all = q => [...document.querySelectorAll(q)];
const DATA = {
  oral: ["経口・単回投与", "12例、100 mg、48 hまで"],
  lowdose: ["経口・低用量（BLQと欠測あり）", "8例、5 mg。全点BLQの例、時刻・濃度の欠測を含む"],
  iv: ["静注ボーラス", "6例、50 mg。投与直後（0 h）の採血なし"] };
const NAME = { CMAX: "Cmax", TMAX: "Tmax", AUCLST: "AUClast", AUCINT: "AUCINT", LAMZ: "λz", LAMZHL: "t½", AUCIFO: "AUCinf", AUCPEO: "外挿率", CLFO: "CL/F", VZFO: "Vz/F" };
const ORDER = ["CMAX", "TMAX", "AUCLST", "AUCINT", "LAMZHL", "AUCIFO", "AUCPEO", "CLFO", "VZFO", "LAMZ"];
const DEFAULT_SQL = "SELECT *\nFROM data\nORDER BY ID, TIME_H";
const state = { dataset: "oral", sql: DEFAULT_SQL, input: null, result: null, key: "", scale: "linear", chosen: "", busy: false };
const report = window.report = { errors: [], times: {}, state };
const began = performance.now(), message = e => String(e?.message ?? e).replace(/^Error( in [^:]*)?:\s*/, "").split(/\n\s*LINE \d+:/)[0].trim();
const restore = t => ({ names: t.names, types: t.types, columns: t.columns.map((c, i) => t.types[i] === "number" ? c.map(v => v === null ? null : Number(v)) : c) });
const column = (t, n) => t.columns[t.names.indexOf(n)];

// The conditions sent to the local calculation. tools/build.R keeps the same defaults for its reference answers.
function specification() {
  const number = id => { const e = $(id); if (e.value === "" || !e.checkValidity()) { e.closest("details")?.setAttribute("open", ""); e.focus(); throw new Error(`「${e.closest("label").firstChild.textContent.trim()}」に正しい数値を入れてください。`); } return Number(e.value); };
  const s = { id: "ID", time: "TIME_H", concentration: "CONC", groups: ["STUDYID", "PERIOD", "ANALYTE"].filter(n => state.input.names.includes(n)), time_unit: "h",
    unit_column: state.input.names.includes("UNIT") ? "UNIT" : "", blq_column: state.input.names.includes("BLQ") ? "BLQ" : "", blq: $("blq").value, all_blq_policy: "missing", start: 0, end: null,
    c0_method: $("c0_method").value, auc_method: $("auc_method").value, terminal_method: "none", dosing_context: "single", dose_history_confirmed: true,
    terminal_min_r_squared: .9, terminal_min_span_ratio: 2, aucinf_max_extrap_pct: 20, terminal_qc_action: "withhold" };
  if ($("terminal").checked) Object.assign(s, { terminal_method: "auto", terminal_min_r_squared: number("r2"), terminal_min_span_ratio: number("span"), aucinf_max_extrap_pct: number("extrap") });
  // CL/F and Vz/F need an actual oral dose.
  if ($("terminal").checked && ["DOSE_MG", "DOSE_UNIT", "ROUTE"].every(n => state.input.names.includes(n)) && column(state.input, "ROUTE").every(v => v === "ORAL"))
    Object.assign(s, { dose: { amount_column: "DOSE_MG", unit_column: "DOSE_UNIT", basis: "absolute", meaning: "actual_administered", reference: "declared_profile", route_column: "ROUTE", extravascular_values: ["ORAL"] }, derived_parameters: ["CLFO", "VZFO"] });
  if ($("end_mode").value === "fixed") { s.end = number("end"); const t = number("tolerance"); if (t > 0) s.end_tolerance_h = t; if ($("aucint").checked) s.include_aucint = true; }
  return s;
}
window.pkSpecification = specification;
const currentKey = () => JSON.stringify([state.dataset, state.sql, ...all("#settings section:nth-of-type(2) :is(select,input)").map(e => e.type === "checkbox" ? e.checked : e.value)]);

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
  if (!id || !time || !conc || t.types[t.names.indexOf("TIME_H")] !== "number" || t.types[t.names.indexOf("CONC")] !== "number") { $("chart").textContent = "図とNCAには、ID、TIME_H（数値）、CONC（数値）の列が必要です。"; $("chart-note").textContent = ""; return; }
  const points = id.map((v, i) => ({ id: v, key: v, t: time[i], c: conc[i] }));
  const end = $("end_mode").value === "fixed" ? Number($("end").value) : 0;
  const fit = state.chosen && state.result && !state.old ? terminalOf(state.chosen) : null;
  $("terminal-note").hidden = !state.result || state.old; $("terminal-note").textContent = fit?.text ?? (state.chosen ? `${state.chosen}の終末相は計算していません。` : "被験者を選ぶと、終末相の根拠を表示します。");
  const { hidden } = draw($("chart"), points, { log: state.scale === "log", chosen: state.chosen, end, unit: unit?.find(Boolean) ?? "", fit: fit?.points ? { ...fit, points: new Set(points.filter(p => p.key === state.chosen && p.c > 0 && p.t >= fit.start && p.t <= fit.end).map(p => p.t)) } : null, onPick: key => pick(key) });
  const count = blq?.filter(v => v === "Y").length ?? 0;
  $("chart-note").textContent = [fit?.points ? (state.scale === "log" ? "破線と白丸は、終末相の回帰直線と使った点です。" : "「対数」にすると、終末相の回帰直線を表示します。") : "線は被験者1例ずつです。線を選ぶと強調します。", hidden ? `${hidden}点は表示していません（${[count && "BLQ", points.some(p => p.t === null) && "時刻の欠測", points.some((p, i) => p.c === null && blq?.[i] !== "Y") && "濃度の欠測", state.scale === "log" && points.some(p => p.c === 0) && "対数で表せない0"].filter(Boolean).join("、")}）。` : ""].join("");
}
function terminalOf(id) {
  const t = state.result.terminal, i = column(t, "ID").indexOf(id); if (i < 0) return null;
  const v = n => column(t, n)[i], issue = v("LZ_ISSUE"); if (v("LZ_N") === null) return $("terminal").checked && issue ? { text: `${id}の終末相：${issue}` } : null;
  const half = Math.LN2 / -v("LZ_SLOPE"), d = state.result.data, used = column(d, "AVAL")[column(d, "ID").findIndex((x, k) => x === id && column(d, "PARAMCD")[k] === "LAMZ")] !== null;
  return { points: true, start: v("LZ_START_H"), end: v("LZ_END_H"), slope: v("LZ_SLOPE"), intercept: v("LZ_LOG_INTERCEPT"),
    text: `${id}の終末相：${short(v("LZ_START_H"))}〜${short(v("LZ_END_H"))} hの${v("LZ_N")}点、R² ${v("LZ_R2").toFixed(4)}、区間幅は半減期の${v("LZ_SPAN").toFixed(1)}倍、t½ ${short(half)} h${used ? "" : `。採用していません（${issue.replace("、AUClastを計算できません", "").replace("ため要確認です", "ためです")}）`}` };
}
function pick(key) { state.chosen = key; $("subject").value = key; all("tr.pick").forEach(r => r.classList.toggle("on", r.dataset.id === key)); all("tr.pick button").forEach(b => b.setAttribute("aria-pressed", b.textContent === key)); paintChart(); }
async function loadInput() {
  state.input = await runSql(state.sql);
  const rows = state.input.columns[0]?.length ?? 0, ids = [...new Set(column(state.input, "ID") ?? [])].filter(v => v !== null).sort();
  $("subject").replaceChildren(new Option("なし", ""), ...ids.map(v => new Option(v, v))); if (!ids.includes(state.chosen)) state.chosen = ""; $("subject").value = state.chosen;
  $("input-title").textContent = `入力データ（${rows}行・${state.input.names.length}列）`;
  table($("input-table"), state.input.names, state.input.columns[0].slice(0, 500).map((_, i) => state.input.columns.map(c => c[i])));
  paintChart(); mark();
}
async function applySql(text) {
  const before = state.sql; $("sql-error").hidden = true; $("apply-sql").disabled = true;
  try { state.sql = text; await loadInput(); } catch (e) { state.sql = before; $("sql-error").textContent = message(e); $("sql-error").hidden = false; } finally { $("apply-sql").disabled = false; }
}
async function choose(name) {
  // Conditions chosen for one dataset can be wrong for the next, so each starts from the defaults.
  const controls = all("#settings section:nth-of-type(2) :is(select,input)"), initial = e => e.type === "checkbox" ? e.checked === e.defaultChecked : e.tagName === "SELECT" ? e.selectedIndex === 0 : e.value === e.defaultValue;
  $("reset-note").hidden = controls.every(initial);
  for (const e of controls) e.type === "checkbox" ? e.checked = e.defaultChecked : e.tagName === "SELECT" ? e.selectedIndex = 0 : e.value = e.defaultValue;
  $("c0_method").options[1].disabled = name === "iv"; $("c0-note").hidden = name !== "iv"; $("end-fields").hidden = true; $("terminal-box").hidden = false;
  state.dataset = name; state.sql = DEFAULT_SQL; $("sql").value = DEFAULT_SQL; $("sql-error").hidden = true; await openTable(name); await loadInput(); }

function paintResult(r) {
  const d = r.data, [ids, codes, values, units] = ["ID", "PARAMCD", "AVAL", "AVALU"].map(n => column(d, n)), order = [...new Set(codes)].sort((a, b) => ORDER.indexOf(a) - ORDER.indexOf(b));
  const wide = new Map(); ids.forEach((id, i) => { if (!wide.has(id)) wide.set(id, {}); wide.get(id)[codes[i]] = values[i]; });
  const unit = Object.fromEntries(codes.map((c, i) => [c, units[i]])), heads = order.map(c => [NAME[c] ?? c, unit[c]]);
  const body = $("nca-body"); body.replaceChildren();
  const add = (tag, text, cls) => { const e = document.createElement(tag); if (text) e.textContent = text; if (cls) e.className = cls; body.append(e); return e; };
  const notes = new Map(); column(r.notes, "TEXT").forEach((text, i) => { const id = column(r.notes, "ID")[i]; if (!notes.has(text)) notes.set(text, []); if (id) notes.get(text).push(id); });
  // Unnamed lines only repeat the subject-level ones, and "no AUCinf" follows from "no AUClast".
  if ([...notes.values()].some(who => who.length)) for (const [text, who] of [...notes]) if (!who.length || text.endsWith("AUClastを計算できません") || text.startsWith("CLFO・VZFO：採用可能な")) notes.delete(text);
  const noStart = [...notes.keys()].some(text => text.includes("解析開始時点の濃度がありません"));
  const people = who => who.length === wide.size && who.length > 1 ? "全例：" : who.length > 4 ? `${wide.size}例中${who.length}例：` : who.length ? who.join("、") + "：" : "";
  if (notes.size) { const box = add("div", "確認が必要な点があります。", "notice"), list = document.createElement("ul"); box.append(list);
    for (const [text, who] of notes) { const li = document.createElement("li"); li.title = who.join("、"); li.textContent = people(who) + text.replace("。投与基準から解析する場合はC0補完方針を選択してください", "").replace(/\b(CMAX|TMAX|AUCLST|AUCINT|LAMZHL|LAMZ|AUCIFO|AUCPEO|CLFO|VZFO)\b/g, c => c === "AUCPEO" ? "AUCinfの外挿率" : NAME[c]); list.append(li); } }
  if (noStart) add("p", state.dataset === "iv" ? "静注ボーラスの0 hの濃度は、逆外挿で求めるのが一般的です。このデモは逆外挿に対応していないため、AUCを出していません。" : "投与前の濃度を0とみなしてよい場合は、「投与時の濃度（C0）がないとき」を「0とする」にすると計算できます。", "notice");
  const middle = column(r.between, "ID"); if (middle.length && $("blq").value === "zero") add("p", `${middle.map((id, i) => `${id}の${short(column(r.between, "TIME_H")[i])} h`).join("、")}は、前後が定量値のBLQです。0として計算したため、AUCが低く出るおそれがあります。投与前だけを0にするには、BLQを「除外する」、投与時の濃度を「0とする」にしてください。`, "notice");
  const gap = column(r.gaps, "AFTER"); if (gap.length) { const need = Math.ceil(Number(((Math.max(...gap) - Number($("end").value)) * 100).toFixed(6))) / 100; add("p", `終了直後の採血も含めるには、終了後の許容幅を${need} h以上にします。試験で決めた採血の許容時間に合わせてください。`, "notice"); }
  add("h3", "被験者ごとの値"); table(add("div", "", "scroll"), ["ID", ...heads], [...wide].map(([id, v]) => [id, ...order.map(c => v[c] ?? "—")]), { label: "被験者ごとの値", row: (tr, row) => { const b = document.createElement("button"); b.type = "button"; b.textContent = row[0]; b.setAttribute("aria-pressed", row[0] === state.chosen); tr.cells[0].replaceChildren(b); tr.className = "pick"; tr.dataset.id = row[0]; tr.classList.toggle("on", row[0] === state.chosen); tr.onclick = () => pick(state.chosen === row[0] ? "" : row[0]); } });
  add("p", "「—」は計算できないか、採用基準を満たさない値です。IDを選ぶと、図で強調し、終末相の根拠を表示します。", "hint");
  add("h3", "要約"); const s = r.summary, stats = ["N", "平均", "SD", "算術CV%", "幾何平均", "幾何CV%", "中央値", "最小", "最大"];
  table(add("div", "", "scroll"), ["項目", ...order.map(c => [NAME[c] ?? c, unit[c]])], stats.map(n => [n === "N" ? "例数" : n, ...order.map(c => { const v = column(s, n)[column(s, "PARAMCD").indexOf(c)]; return n === "N" ? `${v ?? 0} / ${wide.size}` : v ?? "—"; })]), { label: "要約" });
  const left = new Map(); for (const c of order) { const who = [...wide].filter(([, v]) => v[c] === null).map(([id]) => id); if (who.length) { const k = who.length === wide.size ? "全例" : who.join("、"); left.set(k, [...(left.get(k) ?? []), NAME[c] ?? c]); } }
  if (left.size) add("p", "要約に含まれない被験者：" + [...left].map(([who, what]) => `${who}（${what.join("、")}）`).join("／"), "hint");
  for (const box of body.querySelectorAll(".scroll")) if (box.scrollWidth > box.clientWidth + 1) { const p = document.createElement("p"); p.className = "hint"; p.textContent = "右へスクロールすると、残りの項目が見られます。"; box.before(p); }
  add("p", "表は有効数字4桁です。CSVには計算したままの値と、解析区間や除外理由を含む全列を出力します。Tmaxは平均を計算しません。", "hint");
}
let rReady;
$("run").onclick = async () => {
  if (state.busy) return; let spec;
  try { if (!state.input) throw new Error("データを準備しています。少し待ってからもう一度押してください。");
    if (["ID", "TIME_H", "CONC"].some(n => !state.input.names.includes(n))) throw new Error("ID、TIME_H、CONCの列が必要です。SQLを確認してください。"); spec = specification(); }
  catch (e) { $("run-note").className = "error"; $("run-note").textContent = e.message; return; }
  const key = currentKey(), input = state.input, dataset = state.dataset, sql = state.sql, t = performance.now();
  state.busy = true; $("run").disabled = true; $("run-note").className = "hint"; $("run-note").textContent = report.versions ? "計算しています" : "計算の準備が終わりしだい実行します";
  try { await rReady; const r = await runNca(input, spec); state.result = { ...r, dataset, sql, spec }; state.key = key; state.old = false; paintResult(r); mark(); paintChart(); $("reset-note").hidden = true; const points = $("nca-body").querySelectorAll(".notice li, p.notice").length; $("run-note").textContent = `計算しました（${((performance.now() - t) / 1000).toFixed(1)}秒）${points ? `。確認が必要な点が${points}件あります` : ""}`;
    const chart = $("chart-section"), stuck = getComputedStyle(chart).position === "sticky"; document.documentElement.style.scrollPaddingTop = stuck ? chart.offsetHeight + 10 + "px" : "";
    $("nca-section").scrollIntoView({ block: "start" }); }
  catch (e) { report.errors.push(message(e)); $("run-note").className = "error"; $("run-note").textContent = "計算できませんでした。" + message(e); }
  finally { state.busy = false; $("run").disabled = false; }
};
function save(name, text, type) { const a = document.createElement("a"); a.href = URL.createObjectURL(new Blob([text], { type })); a.download = name; a.click(); setTimeout(() => URL.revokeObjectURL(a.href), 5000); }
$("save-csv").onclick = () => save(`nca_${state.result.dataset}.csv`, state.result.csv + "\n", "text/csv;charset=utf-8");
$("save-spec").onclick = () => save(`nca_${state.result.dataset}_conditions.json`, JSON.stringify({ dataset: state.result.dataset, sql: state.result.sql, specification: state.result.spec, versions: report.versions }, null, 2), "application/json");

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
  try { await rReady; const expected = await fetch("data/expected.json").then(r => r.json());
    const add = (kind, name, parts) => { const c = parts.reduce((a, b) => ({ cells: a.cells + b.cells, exact: a.exact + b.exact, max: Math.max(a.max, b.max), wrong: a.wrong + b.wrong, first: a.first || b.first })); checks.push({ kind, name, ...c }); rows.push([kind, name, c.wrong ? "不一致" : "一致", `${c.exact.toLocaleString()} / ${c.cells.toLocaleString()}`, c.max ? c.max.toExponential(1) : "0", c.first]); };
    for (const q of expected.sql) add("SQL", q.sql.length > 56 ? q.sql.slice(0, 56) + "…" : q.sql, [compare(await runSql(q.sql), q.answer)]);
    for (const c of expected.nca) { const r = await runNca(await runSql(`SELECT * FROM ${c.data}`), c.spec); add("NCA", c.name, Object.entries(c.answer).map(([k, v]) => compare(r[k], v))); }
    table($("check-table"), ["種類", "内容", "判定", "完全に同じ値", "最大の相対差", "違い"], rows); $("check-note").textContent = `${checks.filter(c => !c.wrong).length} / ${checks.length}件が一致しました`; }
  catch (e) { report.errors.push(message(e)); $("check-note").textContent = "照合できませんでした。" + message(e); } finally { $("check").disabled = false; }
};

for (const [k, [title, note]] of Object.entries(DATA)) { const l = document.createElement("label"), i = document.createElement("input"), s = document.createElement("small"); Object.assign(i, { type: "radio", name: "dataset", value: k, checked: k === "oral", disabled: true }); s.textContent = note; l.append(i, title, s); $("datasets").append(l); i.onchange = () => choose(k); }
$("sql").value = DEFAULT_SQL; $("apply-sql").onclick = () => applySql($("sql").value); $("reset-sql").onclick = () => { $("sql").value = DEFAULT_SQL; if (state.input) applySql(DEFAULT_SQL); };
all("[data-sql]").forEach(b => b.onclick = () => { $("sql").value = b.dataset.sql; if (state.input) applySql(b.dataset.sql); });
const sync = () => { $("end-fields").hidden = $("end_mode").value !== "fixed"; $("terminal-box").hidden = !$("terminal").checked; paintChart(); mark(); };
$("settings").addEventListener("input", e => { if (!e.target.closest("#sql-box,#datasets")) sync(); }); $("subject").onchange = e => pick(e.target.value);
all("[data-scale]").forEach(b => b.onclick = () => { state.scale = b.dataset.scale; all("[data-scale]").forEach(x => x.setAttribute("aria-pressed", x === b)); paintChart(); });
let width = 0; new ResizeObserver(([e]) => { if (Math.abs(e.contentRect.width - width) > 1) { width = e.contentRect.width; paintChart(); } }).observe($("chart"));
const status = (text, cls = "") => { $("status").textContent = text; $("status").className = "status " + cls; };
sync();
rReady = startR(text => status(text)).then(v => { report.versions = { ...report.versions, ...v }; report.times.r = (performance.now() - began) / 1000; });
rReady.catch(() => {});
try {
  const tables = await fetch("data/tables.json").then(r => r.json());
  const duck = await startDuck(tables); report.times.duckdb = (performance.now() - began) / 1000;
  all("#datasets input").forEach(i => i.disabled = false); $("apply-sql").disabled = false; await choose("oral"); report.times.firstView = (performance.now() - began) / 1000;
  await rReady; report.versions.DuckDB = duck; status("計算できます", "ready"); $("check").disabled = false;
  $("versions").textContent = `R ${report.versions.R}、PKNCA ${report.versions.PKNCA}、DuckDB ${duck}`;
} catch (e) { report.errors.push(message(e)); status("読み込めませんでした。通信を確かめて、ページを再読み込みしてください。", "failed"); }
report.ready = true;
