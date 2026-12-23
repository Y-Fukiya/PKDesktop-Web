// Turns one file with concentrations into the columns the page already uses. No network and no page elements here.
export const MAX_BYTES = 20 * 1024 * 1024, MAX_ROWS = 50000;
export const CANONICAL = ["STUDYID", "ID", "PERIOD", "ANALYTE", "TIME_H", "CONC", "UNIT", "BLQ", "DOSE", "DOSE_UNIT", "ROUTE"];
const NUMBER = /^[+-]?(\d+\.?\d*|\.\d+)(e[+-]?\d+)?$/i, BLANK = /^(\.|NA|N\/A|NS|NR|MISSING|欠測)?$/i;
const BLQ = /^(<.*|BLQ|BQL|BLOQ|BLLOQ|<?\s*LLOQ( ?未満)?|(BELOW|LESS THAN) .*|定量下限未満|検出限界未満)$/i;
const YES = new Set(["Y", "YES", "TRUE", "T", "1"]), NO = new Set(["N", "NO", "FALSE", "F", "0", ""]);
export const ROUTES = { "ORAL": "経口", "EXTRAVASCULAR": "経口以外の血管外（皮下、筋注など）", "INTRAVENOUS BOLUS": "静注ボーラス", "INTRAVENOUS INFUSION": "点滴静注", "OTHER": "その他" };
const text = v => v === null || v === undefined ? "" : String(v).trim();
const number = v => { if (typeof v === "number") return Number.isFinite(v) ? v : null; const t = text(v); return BLANK.test(t) ? null : NUMBER.test(t) ? Number(t) : NaN; };
const listed = (values, n = 3) => [...new Set(values)].slice(0, n).map(v => `「${v}」`).join("") + (new Set(values).size > n ? "など" : "");

export function decode(bytes) {
  if (bytes[0] === 0xff && bytes[1] === 0xfe) return new TextDecoder("utf-16le").decode(bytes);
  if (bytes[0] === 0xfe && bytes[1] === 0xff) return new TextDecoder("utf-16be").decode(bytes);
  for (const code of ["utf-8", "shift_jis"]) try { return new TextDecoder(code, { fatal: true }).decode(bytes); } catch { /* try the next one */ }
  throw new Error("文字コードを判別できません。UTF-8かShift_JISで保存してください。");
}
export function parseCsv(source) {
  if (source.includes("\0")) throw new Error("CSVとして読めません。ファイルの形式を確認してください。");
  const first = source.slice(0, source.search(/[\r\n]|$/)), mark = [",", "\t", ";"].map(d => [d, first.split(d).length]).sort((a, b) => b[1] - a[1])[0][0];
  const rows = [], lines = []; let row = [], cell = "", quoted = false, closed = false, line = 1, start = 1;
  const push = () => { row.push(cell); cell = ""; closed = false; }, end = () => { push(); if (row.length > 1 || row[0] !== "") { rows.push(row); lines.push(start); } row = []; start = line; };
  for (let i = 0; i < source.length; i++) { const c = source[i];
    if (quoted) { if (c === '"') { if (source[i + 1] === '"') { cell += c; i++; } else { quoted = false; closed = true; } } else { if (c === "\n") line++; cell += c; } }
    else if (c === '"' && cell === "" && !closed) quoted = true;
    else if (c === mark) push();
    else if (c === "\n" || c === "\r") { if (c === "\r" && source[i + 1] === "\n") i++; line++; end(); }
    else cell += c; }
  if (quoted) throw new Error(`${start}行目からの引用符（"）が閉じていません。`);
  if (cell !== "" || row.length) end();
  if (rows.length < 2) throw new Error("データの行がありません。1行目を列名、2行目以降をデータにしてください。");
  const names = rows.shift().map(n => n.replace(/^\ufeff/, "").trim()); lines.shift();
  const wrong = rows.findIndex(r => r.length !== names.length); if (wrong >= 0) throw new Error(`${lines[wrong]}行目の列数（${rows[wrong].length}）が、列名の数（${names.length}）と違います。`);
  return checked({ names, labels: names.map(() => ""), columns: names.map((_, i) => rows.map(r => r[i].trim() === "" ? null : r[i])) });
}
export function checked(file) {
  if (file.names.some(n => !n)) throw new Error("名前のない列があります。1行目に、すべての列の名前を入れてください。");
  const seen = new Set(); for (const n of file.names) { if (seen.has(n.toUpperCase())) throw new Error(`列名「${n}」が重複しています。`); seen.add(n.toUpperCase()); }
  const rows = file.columns[0]?.length ?? 0; if (!rows) throw new Error("データの行がありません。");
  if (rows > MAX_ROWS) throw new Error(`${rows.toLocaleString()}行あります。このデモで読めるのは${MAX_ROWS.toLocaleString()}行までです。`);
  return file;
}

// Names are only a starting point: the person sees every choice and can change it.
const USUAL = { id: ["USUBJID", "SUBJID", "ID", "SUBJECT", "SUBJ", "被験者ID", "被験者番号", "被験者"], time: ["TIME_H", "AFRLT", "ARRLT", "TAD", "TIME", "NFRLT", "NRRLT", "PCTPTNUM", "経過時間", "投与後時間", "時間"], conc: ["CONC", "PCSTRESN", "DV", "AVAL", "CONCENTRATION", "PCSTRESC", "PCORRES", "濃度", "血中濃度", "血漿中濃度"],
  unit: ["UNIT", "PCSTRESU", "AVALU", "CONCU", "DVU", "PCORRESU", "濃度単位", "単位"], blq: ["BLQ", "BLQFL", "BLQFN", "BQL", "BQLFL", "BLOQ", "BLOQFL", "CENS"], skip: ["MDV", "EVID"],
  dose: ["DOSE_MG", "DOSE", "EXDOSE", "DOSEA", "AMT", "投与量"], dose_unit: ["DOSE_UNIT", "DOSEU", "EXDOSU", "投与量単位"], route: ["ROUTE", "EXROUTE", "投与経路"], study: ["STUDYID", "STUDY"], period: ["PERIOD", "APERIOD", "投与期"], analyte: ["ANALYTE", "PCTESTCD", "PARAMCD", "PARAM", "PCTEST", "測定対象"] };
export function guess(file) {
  const upper = file.names.map(n => n.toUpperCase()), of = n => file.columns[file.names.indexOf(n)], map = {};
  const numeric = n => { const v = of(n).filter(x => !BLQ.test(text(x))).map(number).filter(x => x !== null); return v.length > 0 && v.filter(x => !Number.isNaN(x)).length / v.length > .5; };
  for (const [role, usual] of Object.entries(USUAL)) map[role] = usual.map(u => file.names[upper.indexOf(u)]).find(n => n && (!["time", "conc", "dose"].includes(role) || numeric(n))) ?? "";
  // Below-limit results are often recorded only in the original text column.
  if (!map.blq) map.blq = ["PCSTRESC", "PCORRES", "AVALC"].map(u => file.names[upper.indexOf(u)]).find(n => n && n !== map.conc && of(n).some(v => BLQ.test(text(v)))) ?? "";
  map.time_unit = /_(H|HR|HRS|HOURS?)$/i.test(map.time) ? "h" : /_MIN$/i.test(map.time) ? "min" : ""; map.unit_text = ""; map.dose_unit_text = /_MG$/i.test(map.dose) ? "mg" : ""; map.routes = {};
  return map;
}
export function routeOf(value) {
  const v = value.toUpperCase();
  if (/INFUS|DRIP|点滴/.test(v)) return "INTRAVENOUS INFUSION";
  if (/INTRAVEN|^I\.?V\.?\b|静注|静脈/.test(v)) return /BOLUS|PUSH|ボーラス|急速/.test(v) ? "INTRAVENOUS BOLUS" : "";
  if (/^(ORAL|PO|P\.O\.|BY MOUTH|経口)/.test(v)) return "ORAL";
  return /SUBCUT|INTRAMUSC|^(SC|IM)$|皮下|筋/.test(v) ? "EXTRAVASCULAR" : "OTHER";
}

export function normalise(file, map) {
  const errors = [], notices = [], rows = file.columns[0].length, of = n => n ? file.columns[file.names.indexOf(n)] : null, out = { errors, notices };
  const need = (ok, message) => { if (!ok) errors.push(message); return ok; };
  const fine = [need(map.id, "被験者IDの列を選んでください。"), need(map.time, "投与からの経過時間の列を選んでください。"), need(map.time_unit, "時間の単位を選んでください。"), need(map.conc, "濃度の列を選んでください。"),
    need(map.unit || map.unit_text.trim(), "濃度の単位の列を選ぶか、単位を入力してください。")];
  const roles = ["id", "time", "conc", "unit", "skip", "dose", "dose_unit", "study", "period", "analyte"].filter(r => map[r]), twice = roles.find((r, i) => roles.some((q, j) => j < i && map[q] === map[r]));
  if (twice) fine.push(need(false, `「${map[twice]}」を2つの項目に割り当てています。`));
  if (fine.some(x => !x)) return out;
  const all = Array.from({ length: rows }, (_, i) => i);
  // Rows marked as doses carry no concentration, but may hold the only record of the dose.
  let skipped = new Set();
  if (map.skip) { const v = of(map.skip).map(x => text(x).toUpperCase()), odd = v.filter(x => !YES.has(x) && !NO.has(x) && !NUMBER.test(x)); if (odd.length) errors.push(`「${map.skip}」に、Y・Nや数値でない値${listed(odd)}があります。`); skipped = new Set(all.filter(i => !(NO.has(v[i]) || Number(v[i]) === 0))); }
  const used = all.filter(i => !skipped.has(i)); if (!used.length) { errors.push("計算に使う行がありません。"); return out; }
  const id = of(map.id).map(text), blankId = used.filter(i => !id[i]).length; need(!blankId, `被験者IDが空の行が${blankId}行あります。`);
  const groups = [["study", "STUDYID", "試験"], ["period", "PERIOD", "投与期"], ["analyte", "ANALYTE", "測定対象"]].filter(([r]) => map[r]).map(([r, name, label]) => { const values = of(map[r]).map(text), empty = used.filter(i => !values[i]).length; need(!empty, `${label}（${map[r]}）が空の行が${empty}行あります。`); return { role: r, name, values }; });
  // A dose row names no analyte, so doses are matched on the other keys.
  const key = (i, g = groups) => JSON.stringify([id[i], ...g.map(x => x.values[i])]), event = i => key(i, groups.filter(g => g.role !== "analyte"));

  const factor = { h: 1, min: 1 / 60, day: 24 }[map.time_unit], time = of(map.time).map(number), badTime = used.filter(i => Number.isNaN(time[i]));
  if (badTime.length) errors.push(`時間（${map.time}）に数値でない値${listed(badTime.map(i => text(of(map.time)[i])))}があります。日時の列は使えません。投与からの経過時間を数値にした列を選んでください。`);
  const concText = of(map.conc).map(text), below = new Set(used.filter(i => BLQ.test(concText[i]))), conc = of(map.conc).map((v, i) => below.has(i) ? null : number(v)), badConc = used.filter(i => Number.isNaN(conc[i]));
  if (badConc.length) errors.push(`濃度（${map.conc}）に読み取れない値${listed(badConc.map(i => concText[i]))}が${badConc.length}件あります。数値、BLQ、「<下限値」、空欄のどれかにしてください。`);
  if (below.size) notices.push(`濃度の列にある${listed([...below].map(i => concText[i]))}（${below.size}件）は、BLQとして扱います。`);
  if (map.blq) { const v = of(map.blq).map(x => text(x).toUpperCase()), flag = used.every(i => YES.has(v[i]) || NO.has(v[i])), odd = used.filter(i => !flag && !BLQ.test(v[i]) && !BLANK.test(v[i]) && !NUMBER.test(v[i]) && !NO.has(v[i]) && !YES.has(v[i]));
    const letters = !flag && used.some(i => ["Y", "YES", "TRUE"].includes(v[i]));
    if (odd.length || letters) errors.push(`BLQの列（${map.blq}）に判断できない値${listed(odd.length ? odd.map(i => v[i]) : used.filter(i => !YES.has(v[i]) && !NO.has(v[i])).map(i => v[i]))}があります。`);
    for (const i of used) if (flag ? YES.has(v[i]) : BLQ.test(v[i])) below.add(i); }

  const factorless = u => u.replace(/[µμ]/g, "u").toLowerCase(), unit = map.unit ? of(map.unit).map(text) : all.map(() => map.unit_text.trim()), known = [...new Set(used.map(i => unit[i]).filter(Boolean))];
  const noUnit = used.filter(i => !unit[i] && conc[i] !== null && !below.has(i)).length; need(!noUnit, `濃度の単位（${map.unit}）が空の行が${noUnit}行あります。`); need(known.length, "濃度の単位がありません。");
  if (new Set(known.map(factorless)).size > 1) notices.push(`濃度の単位が${listed(known)}に分かれています。まとめて計算できないため、使う前にSQLで1つに絞ってください（例：WHERE UNIT = '${known[0].replaceAll("'", "''")}'）。`);
  const names = [], columns = [], add = (n, values) => { names.push(n); columns.push(used.map(i => values[i])); };
  for (const g of groups.filter(g => g.role === "study")) add(g.name, g.values); add("ID", id); for (const g of groups.filter(g => g.role !== "study")) add(g.name, g.values);
  const hours = time.map(t => t === null ? null : t * factor);
  add("TIME_H", hours); add("CONC", conc); add("UNIT", unit.map(u => u || (known.length === 1 ? known[0] : null))); add("BLQ", all.map(i => below.has(i) ? "Y" : "N"));

  // One value per subject and period; blank or zero on sampling rows is filled from the dose row.
  const spread = (values, empty, label) => { const seen = new Map(); for (const i of all) if (!empty(values[i])) { const k = event(i); if (!seen.has(k)) seen.set(k, new Set()); seen.get(k).add(values[i]); }
    const many = [...seen].filter(([, s]) => s.size > 1); if (many.length) errors.push(`${label}が途中で変わる被験者がいます（${listed(many.map(([k]) => JSON.parse(k)[0]))}）。${map.steady ? "同じ量を続けている期間だけのファイルにするか、投与期を割り当ててください。" : "1回投与のデータか、投与期の割り当てを確認してください。"}`);
    return all.map(i => { const s = seen.get(event(i)); return s ? [...s][0] : null; }); };
  // A skipped row is a dose only if EVID says so, or if the amount stands on such rows alone; MDV rows often repeat it.
  const given = new Map();
  if (map.skip && map.dose) { const amount = of(map.dose).map(number), evid = /EVID/i.test(map.skip), extra = n => { const i = file.names.findIndex(x => x.toUpperCase() === n); return i < 0 ? null : file.columns[i].map(number); }, more = extra("ADDL"), gap = extra("II");
    if (evid || used.every(i => !(amount[i] > 0))) for (const i of skipped) if (amount[i] > 0 && (!evid || [1, 4].includes(number(of(map.skip)[i])))) { const k = event(i); if (!given.has(k)) given.set(k, []); given.get(k).push(hours[i]);
      if (more?.[i] > 0 && gap?.[i] > 0 && hours[i] !== null) for (let n = 1; n <= Math.min(more[i], 5000); n++) given.get(k).push(hours[i] + n * gap[i] * factor); } }
  out.given = [...given].map(([k, t]) => ({ id: JSON.parse(k)[0], times: t.filter(h => h !== null && !Number.isNaN(h)).sort((a, b) => a - b) })).filter(e => e.times.length);
  if (map.skip && map.dose && !map.steady) { const many = [...given].filter(([, t]) => t.length > 1); if (many.length) errors.push(`投与の行が2行以上ある被験者がいます（${listed(many.map(([k]) => JSON.parse(k)[0]))}）。反復投与の定常状態なら、下の「投与のしかた」で選んでください。`); }
  if (map.dose) { const amount = of(map.dose).map(number), odd = all.filter(i => Number.isNaN(amount[i])), units = map.dose_unit ? of(map.dose_unit).map(text) : all.map(() => map.dose_unit_text.trim());
    const kinds = [...new Set(units.filter(Boolean))], usable = kinds.length && kinds.every(u => /^(g|mg|[uµμ]g|mcg|ng)$/i.test(u));
    if (odd.length) errors.push(`投与量（${map.dose}）に数値でない値${listed(odd.map(i => text(of(map.dose)[i])))}があります。`);
    else if (!kinds.length) errors.push("投与量の単位の列を選ぶか、単位を入力してください。");
    else if (!usable) notices.push(`投与量の単位${listed(kinds)}では、CLとVzを計算できません。mgなどの質量の単位が必要です。`);
    else { const filled = spread(amount, v => v === null || v <= 0, "投与量"), missing = new Set(used.filter(i => filled[i] === null).map(i => id[i])); add("DOSE", filled); add("DOSE_UNIT", spread(units, v => !v, "投与量の単位")); if (missing.size) notices.push(`投与量がない被験者：${listed(missing)}`); } }
  if (map.route) { let route = null;
    if (map.route.startsWith("=")) route = all.map(() => map.route.slice(1));
    else { const raw = spread(of(map.route).map(text), v => !v, "投与経路"), kinds = [...new Set(raw.filter(Boolean))]; out.routes = kinds; const open = kinds.filter(k => !(map.routes[k] ?? routeOf(k)));
      if (kinds.length > 12) errors.push(`投与経路（${map.route}）の値が${kinds.length}種類あります。列を確認してください。`); else if (open.length) errors.push(`投与経路${listed(open)}が、ボーラスか点滴かを選んでください。`);
      route = raw.map(v => v ? map.routes[v] ?? routeOf(v) : null); }
    add("ROUTE", route); const kinds = new Set(used.map(i => route[i])); if (kinds.size > 1) notices.push("投与経路が2種類以上あります。CL、Vz、C0の逆外挿を使うには、SQLで1つの経路に絞ってください。"); }
  // A column left unassigned must not come back under a name the calculation uses.
  const taken = new Set(CANONICAL), mapped = new Set([map.id, map.time, map.conc, map.unit, map.blq, map.skip, map.dose, map.dose_unit, map.route, map.study, map.period, map.analyte]);
  file.names.forEach((n, j) => { if (mapped.has(n) && taken.has(n.toUpperCase())) return; let name = n; while (taken.has(name.toUpperCase())) name += "_ORIG"; taken.add(name.toUpperCase());
    const c = file.columns[j], n2 = c.map(number), numeric = n2.some(v => v !== null) && !n2.some(Number.isNaN) && !c.some(v => typeof v === "string" && /^[+-]?0\d/.test(v.trim())); add(name, numeric ? n2 : c.map(v => v === null ? null : String(v))); });

  out.hours = used.map(i => hours[i]).filter(h => h !== null && !Number.isNaN(h));
  // What the calculation will meet, said before it runs.
  const profiles = new Map(); for (const i of used) { const k = key(i); if (!profiles.has(k)) profiles.set(k, []); profiles.get(k).push(i); }
  const pairs = []; for (const list of profiles.values()) { const at = new Map(); for (const i of list) if (hours[i] !== null && (conc[i] !== null || below.has(i))) { if (at.has(hours[i])) pairs.push([at.get(hours[i]), i]); else at.set(hours[i], i); } }
  if (pairs.length) { const differ = file.names.filter((n, j) => !mapped.has(n) && pairs.every(([a, b]) => text(file.columns[j][a]) !== text(file.columns[j][b])) && new Set(file.columns[j].map(text)).size <= 20);
    notices.push(`同じ被験者に、同じ時刻の濃度が2つ以上あります（${listed(pairs.map(([, i]) => id[i]))}、${pairs.length}件）。その被験者のAUCなどは計算できません。${differ.length ? `「${differ[0]}」の値が違うため、投与期か測定対象に割り当てるか、SQLで絞ってください。` : "投与期や測定対象の割り当てを確認してください。"}`); }
  if (/^(NFRLT|NRRLT|PCTPTNUM)$/i.test(map.time)) notices.push(`「${map.time}」は予定時刻の列とみられます。実測の経過時間があれば、そちらを使ってください。`);
  const negative = used.filter(i => conc[i] < 0).length; if (negative) notices.push(`負の濃度が${negative}件あります。その被験者は計算できません。`);
  const zero = used.filter(i => hours[i] > 0 && conc[i] === 0 && !below.has(i)).length; if (zero) notices.push(`投与後の濃度0が${zero}件あり、BLQの印がありません。このままでは実測の0として使います。BLQなら、BLQの列を割り当ててください。`);
  if (profiles.size === used.length && used.length > 1) notices.push("どの被験者も1点しかありません。IDの列を確認してください。");
  const lost = map.skip ? [...skipped].filter(i => BLQ.test(concText[i]) || (map.blq && (BLQ.test(text(of(map.blq)[i])) || ["Y", "YES", "TRUE", "1"].includes(text(of(map.blq)[i]).toUpperCase())))).length : 0; if (lost) notices.push(`「${map.skip}」で除いた行に、BLQが${lost}件含まれています。BLQとして扱うには、「計算に使わない行の印」を「なし」にしてください。`);
  const noTime = used.filter(i => hours[i] === null).length, noConc = used.filter(i => conc[i] === null && !below.has(i)).length, valid = hours.filter((h, i) => h !== null && !Number.isNaN(h) && !skipped.has(i));
  const low = valid.reduce((a, b) => Math.min(a, b), Infinity), high = valid.reduce((a, b) => Math.max(a, b), -Infinity), subjects = new Set(used.map(i => id[i])).size;
  out.counts = { subjects, profiles: profiles.size, rows: used.length };
  out.summary = [`${subjects}例${profiles.size === subjects ? "" : `・${profiles.size}件の解析単位`}`, `${used.length.toLocaleString()}行${skipped.size ? `（ほか${skipped.size}行は計算に使わない）` : ""}`, valid.length && `時間 ${Number(low.toPrecision(4))}〜${Number(high.toPrecision(4))} h`, `BLQ ${below.size}件`, noConc && `濃度の欠測 ${noConc}件`, noTime && `時間の欠測 ${noTime}件`].filter(Boolean).join("、");
  out.table = { names, columns, types: columns.map(c => typeof c.find(v => v !== null) === "number" ? "number" : "text") };
  ["TIME_H", "CONC"].forEach(n => { out.table.types[names.indexOf(n)] = "number"; });
  return out;
}

// Dose rows tell the interval and the dose times, so a wrong entry can be stopped before it gives a plausible number.
export function suggestInterval(given, hours) {
  const count = list => { const m = new Map(); for (const v of list) { const k = Number(v.toFixed(1)); m.set(k, (m.get(k) ?? 0) + 1); } return m; }, best = m => [...m].sort((a, b) => b[1] - a[1] || b[0] - a[0])[0]?.[0];
  const tau = best(count(given.flatMap(e => e.times.slice(1).map((t, i) => t - e.times[i])).filter(g => g > 0))); if (!tau) return null;
  const times = [...count(given.flatMap(e => e.times)).keys()].sort((a, b) => a - b), at = best(new Map(times.map(t => [t, hours.filter(h => h >= t && h <= t + tau * 1.1).length])));
  return { tau, at, times };
}
export function intervalProblem(given, ids, { tau, at }) {
  const near = tau / 10 + 1e-9, off = [], gaps = [], few = list => listed([...new Set(list.map(x => x.id))]);
  for (const e of given) { if (!ids.has(e.id)) continue; const here = e.times.reduce((a, b) => Math.abs(b - at) < Math.abs(a - at) ? b : a), i = e.times.indexOf(here);
    if (Math.abs(here - at) > near) { off.push({ id: e.id, here }); continue; }
    const gap = i + 1 < e.times.length ? e.times.slice(i + 1).find(t => t > here) - here : i > 0 ? here - e.times[i - 1] : tau; if (Math.abs(gap - tau) > near) gaps.push({ id: e.id, gap }); }
  const show = v => Number(v.toPrecision(4));
  if (off.length) return `「解析する投与の時刻」の${show(at)} hに、投与の行がありません（被験者${few(off)}、最も近い投与は${show(off[0].here)} h）。時刻を確かめてください。一部の被験者だけなら、SQLで除けます。`;
  return gaps.length ? `投与の行では、${show(at)} hの投与の間隔は${show(gaps[0].gap)} hです（被験者${few(gaps)}）。投与間隔の${show(tau)} hを確かめてください。一部の被験者だけなら、SQLで除けます。` : "";
}
