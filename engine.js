// DuckDB and R, both inside this browser tab. Nothing typed here is sent anywhere.
const DUCK = "1.33.1-dev57.0", WEBR = "0.6.1";
const quote = v => v === null ? "\\N" : '"' + String(v).replaceAll('"', '""') + '"';
const sqlType = { number: "DOUBLE", logical: "BOOLEAN", text: "VARCHAR" };
let connection, webR;

export async function startDuck(tables) {
  const duckdb = await import(`https://cdn.jsdelivr.net/npm/@duckdb/duckdb-wasm@${DUCK}/+esm`);
  const bundle = await duckdb.selectBundle(duckdb.getJsDelivrBundles());
  const url = URL.createObjectURL(new Blob([`importScripts("${bundle.mainWorker}");`], { type: "text/javascript" }));
  const db = new duckdb.AsyncDuckDB(new duckdb.VoidLogger(), new Worker(url));
  await db.instantiate(bundle.mainModule, bundle.pthreadWorker);
  await db.open({ query: { castBigIntToDouble: true, castDecimalToDouble: true, castDurationToTime64: true } });
  connection = await db.connect();
  for (const [name, table] of Object.entries(tables)) {
    const rows = table.columns[0].map((_, i) => table.columns.map(c => quote(c[i])).join(","));
    await db.registerFileText(name + ".csv", [table.names.map(quote).join(","), ...rows].join("\n"));
    const columns = table.names.map((n, i) => `CAST("${n}" AS ${sqlType[table.types[i]]}) AS "${n}"`).join(", ");
    await connection.query(`CREATE TABLE ${name} AS SELECT ${columns} FROM read_csv('${name}.csv', all_varchar=true, header=true, nullstr='\\N', quote='"', escape='"')`);
  }
  // From here on, SQL can read the tables above and nothing else.
  await connection.query("SET enable_external_access = false");
  return (await connection.query("SELECT version() AS v")).toArray()[0].v;
}
// File access is already off, so the person's table goes in as plain values.
export async function loadTable(name, table) {
  const cell = v => v === null || v === undefined || Number.isNaN(v) ? "NULL" : `'${String(v).replaceAll("\0", "").replaceAll("'", "''")}'`, id = n => `"${n.replaceAll('"', '""')}"`;
  await connection.query(`CREATE OR REPLACE TABLE pk_next (${table.names.map((n, i) => `${id(n)} ${sqlType[table.types[i]]}`).join(", ")})`);
  for (let i = 0; i < table.columns[0].length; i += 500) { const rows = []; for (let r = i; r < Math.min(i + 500, table.columns[0].length); r++) rows.push(`(${table.columns.map(c => cell(c[r])).join(",")})`); await connection.query(`INSERT INTO pk_next VALUES ${rows.join(",")}`); }
  await connection.query(`CREATE OR REPLACE TABLE ${name} AS SELECT * FROM pk_next`); await connection.query("DROP TABLE pk_next");
}
export const openTable = name => connection.query(`CREATE OR REPLACE VIEW data AS SELECT * FROM ${name}`);
export async function runSql(text) {
  const statement = text.trim().replace(/[;\s]+$/, "");
  if (!statement) throw new Error("SQLを入力してください。");
  // Only a SELECT can stand inside another SELECT, so this refuses everything else.
  await connection.query(`EXPLAIN SELECT * FROM (${statement}\n) AS pk_query`);
  const result = await connection.query(statement), names = result.schema.fields.map(f => f.name);
  if (new Set(names.map(n => n.toLowerCase())).size !== names.length) throw new Error("結果の列名が重複しています。AS で別の名前を付けてください。");
  const columns = names.map((_, i) => Array.from(result.getChildAt(i) ?? [], v => typeof v === "bigint" ? Number(v) : v ?? null));
  if (columns.some(c => c.some(v => v !== null && typeof v === "object"))) throw new Error("リストなど、表にできない型の列があります。文字か数値に変換（CAST）してください。");
  return { names, columns, types: columns.map(c => { const v = c.find(x => x !== null); return typeof v === "number" ? "number" : typeof v === "boolean" ? "logical" : "text"; }) };
}

export async function startR(progress) {
  const { WebR } = await import(`https://webr.r-wasm.org/v${WEBR}/webr.mjs`);
  webR = new WebR(); await webR.init();
  progress("計算の部品を読み込んでいます");
  await webR.installPackages(["PKNCA", "jsonlite", "digest"], { quiet: true });
  await webR.FS.mkdir("/home/web_user/pk");
  for (const f of ["nca_core.R", "web_api.R", "nca_mcp_contract.json"]) {
    const response = await fetch(f, { cache: "no-cache" }); if (!response.ok) throw new Error(f + " を読み込めません");
    await webR.FS.writeFile("/home/web_user/pk/" + f, new Uint8Array(await response.arrayBuffer()));
  }
  await webR.evalRVoid('setwd("/home/web_user/pk"); suppressPackageStartupMessages(library(PKNCA)); core <- new.env(parent = globalenv()); sys.source("nca_core.R", core); sys.source("web_api.R", core)');
  return { R: await webR.evalRString("as.character(getRversion())"), PKNCA: await webR.evalRString('as.character(packageVersion("PKNCA"))') };
}
// SAS files are read by the same R package as the local app; it is fetched only when needed.
let haven;
export async function readSas(bytes, kind) {
  haven ??= webR.installPackages(["haven"], { quiet: true }).then(() => webR.evalRString('as.character(packageVersion("haven"))')).catch(e => { haven = null; throw new Error("SASファイルを読む部品を準備できません。通信を確かめてください。"); });
  const version = await haven, path = `/tmp/pk_input.${kind}`, shelter = await new webR.Shelter();
  try {
    await webR.FS.writeFile(path, bytes);
    const out = await (await shelter.evalR("core$web_sas(path, kind)", { env: { path, kind }, captureStreams: false })).toJs(), part = n => out.values[out.names.indexOf(n)];
    return { version, labels: part("labels").values, ...fromR(part("data")) };
  } finally { await webR.FS.unlink(path).catch(() => {}); await shelter.purge(); }
}
const fromR = frame => ({ names: frame.names, types: frame.values.map(v => ["double", "integer"].includes(v.type) ? "number" : v.type === "logical" ? "logical" : "text"),
  columns: frame.values.map(v => v.values.map(x => typeof x === "number" && Number.isNaN(x) ? null : x)) });
export async function runNca(table, specification, aucTo = null, rules = {}, steady = null, clearance = null) {
  const shelter = await new webR.Shelter();
  try {
    const make = { number: shelter.RDouble, logical: shelter.RLogical, text: shelter.RCharacter };
    const columns = await Promise.all(table.columns.map((c, i) => new make[table.types[i]](c)));
    const env = { columns: await new shelter.RList(columns), fields: await new shelter.RCharacter(table.names), request: JSON.stringify({ specification, auc_to: aucTo, rules, steady, clearance }) };
    const out = await (await shelter.evalR(`local({
      data <- as.data.frame(stats::setNames(columns, fields), stringsAsFactors = FALSE, check.names = FALSE, optional = TRUE)
      request <- jsonlite::fromJSON(request, simplifyVector = FALSE)
      value <- core$web_nca(data, request$specification, request$auc_to, request$steady, request$clearance); value$csv <- core$web_csv(value$data, value$terminal, request$rules); value })`, { env, captureStreams: false })).toJs();
    return Object.fromEntries(out.names.map((n, i) => [n, n === "csv" ? out.values[i].values[0] : fromR(out.values[i])]));
  } finally { await shelter.purge(); }
}
