#!/usr/bin/env node
// Mutation evidence verifier (issue 044). Rejects incomplete, duplicate, stale, or
// fabricated matrix rows and binds the matrix to current candidate inputs by
// recomputing ledger, corpus, expectations, and harness hashes. Any survivor or
// inconclusive row rejects acceptance. Exit 0 only for a complete all-killed matrix.
// Usage: node scripts/mutation-verify.mjs [--matrix scripts/mutation-matrix.json]
import { createHash } from "node:crypto";
import { existsSync, readFileSync, readdirSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const repoRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const GATE_COMMAND = "node scripts/release-gate.mjs [candidate-dist]";
const ENGINES = ["ast-grep", "error-prone", "java-lint"];
const greater = (a, b) => a > b;
const cmpStr = (a, b) => (a === b ? 0 : greater(a, b) ? 1 : -1);
function sha256Hex(bytes) { return createHash("sha256").update(bytes).digest("hex"); }
function sha256File(file) { return sha256Hex(readFileSync(file)); }
function sha256Text(text) { return sha256Hex(Buffer.from(text, "utf8")); }
function parseCsvLine(line) {
  const fields = []; let cur = ""; let quoted = false;
  for (let i = 0; i !== line.length; i++) {
    const ch = line[i];
    if (quoted) {
      if (ch === '"') { if (line[i + 1] === '"') { cur += '"'; i++; } else quoted = false; }
      else cur += ch;
    } else if (ch === '"') quoted = true;
    else if (ch === ",") { fields.push(cur); cur = ""; }
    else cur += ch;
  }
  fields.push(cur);
  return fields;
}
function readCsv(file) {
  const lines = readFileSync(file, "utf8").split("\n");
  const header = parseCsvLine(lines[0]);
  const rows = [];
  for (let i = 1; i !== lines.length; i++) {
    if (lines[i].trim() === "") continue;
    const fields = parseCsvLine(lines[i]);
    const row = {};
    header.forEach((h, idx) => { row[h] = fields[idx] === undefined ? "" : fields[idx]; });
    rows.push(row);
  }
  return rows;
}
function collectFiles(dir) {
  const out = [];
  const names = readdirSync(dir, { withFileTypes: true }).sort((a, b) => cmpStr(a.name, b.name));
  for (const entry of names) {
    const full = path.join(dir, entry.name);
    if (entry.isDirectory()) out.push(...collectFiles(full));
    else out.push(full);
  }
  return out;
}
function corpusHash(root) {
  const files = [path.join(root, "rules/sgconfig.yml"), ...collectFiles(path.join(root, "rules/sg_rules"))];
  const entries = files.map((file) => ({ relative: path.relative(root, file).split(path.sep).join("/").replace(/^rules\//, ""), bytes: readFileSync(file) }));
  entries.sort((a, b) => cmpStr(a.relative, b.relative));
  const digest = createHash("sha256");
  for (const entry of entries) {
    digest.update(Buffer.from(entry.relative, "utf8"));
    digest.update(Buffer.from([0]));
    digest.update(Buffer.from(String(entry.bytes.length), "utf8"));
    digest.update(Buffer.from("\n", "utf8"));
    digest.update(entry.bytes);
    digest.update(Buffer.from([0]));
  }
  return digest.digest("hex");
}
function combinedHash(pairs) {
  const digest = createHash("sha256");
  const sorted = [...pairs].sort((a, b) => cmpStr(a[0], b[0]));
  for (const [name, bytes] of sorted) {
    digest.update(Buffer.from(name, "utf8"));
    digest.update(Buffer.from([0]));
    digest.update(Buffer.from(String(bytes.length), "utf8"));
    digest.update(Buffer.from("\n", "utf8"));
    digest.update(bytes);
    digest.update(Buffer.from([0]));
  }
  return digest.digest("hex");
}
function harnessHash(root) {
  const names = ["scripts/release-gate.mjs", "scripts/rules-test.java", "scripts/verify-manifest.mjs", "scripts/root-bleep.mjs", "scripts/mutation-proof.mjs"];
  return combinedHash(names.map((n) => [n, readFileSync(path.join(root, n))]));
}
function livePairs(root) {
  const rows = readCsv(path.join(root, "rules/rule-ledger.csv")).filter((r) => r.status === "live");
  const pairs = rows.map((r) => ({ engine: r.engine, rule: r.rule_id }));
  pairs.sort((a, b) => cmpStr(ENGINES.indexOf(a.engine), ENGINES.indexOf(b.engine)) || cmpStr(a.rule, b.rule));
  return pairs;
}
function witnessFor(root, expectations, pair) {
  if (pair.engine === "ast-grep") {
    const file = "rules/test/" + pair.rule + ".yml";
    if (!existsSync(path.join(root, file))) return null;
    return { file, linesPrefix: "invalid x" };
  }
  const kindRank = { positive: 0, support: 1, collateral: 2, defect: 3 };
  const cands = expectations.filter((r) => r.engine === pair.engine && r.rule === pair.rule && r.lines !== "" && r.lines !== "-");
  cands.sort((a, b) => {
    const ka = kindRank[a.kind] === undefined ? 9 : kindRank[a.kind];
    const kb = kindRank[b.kind] === undefined ? 9 : kindRank[b.kind];
    return ka - kb || cmpStr(a.file, b.file) || cmpStr(a.lines, b.lines);
  });
  if (cands.length === 0) return null;
  const w = cands[0];
  return { file: "engine/fixtures/" + pair.engine + "/" + w.file, lines: w.lines, expected: w.file + " rule " + pair.rule + " lines [" + w.lines.split(";").join(", ") + "] (" + w.kind + ")" };
}
function main() {
  let matrixPath = path.join(repoRoot, "scripts/mutation-matrix.json");
  const argv = process.argv.slice(2);
  for (let i = 0; i !== argv.length; i++) {
    if (argv[i] === "--matrix") matrixPath = path.resolve(argv[++i]);
    else { console.error("mutation-verify: FAIL unknown option " + argv[i]); return 2; }
  }
  const problems = [];
  const bad = (m) => problems.push(m);
  if (!existsSync(matrixPath)) { console.error("mutation-verify: FAIL matrix missing at " + matrixPath); return 1; }
  let matrix;
  try { matrix = JSON.parse(readFileSync(matrixPath, "utf8")); } catch (e) { console.error("mutation-verify: FAIL matrix is not JSON: " + e.message); return 1; }
  const meta = matrix.meta || {};
  const rows = Array.isArray(matrix.rows) ? matrix.rows : [];
  if (meta.schema !== "fbrgates.mutation-matrix/v1") bad("meta.schema mismatch");
  if (!/^[0-9a-f]{40}$/.test(meta.base_revision || "")) bad("meta.base_revision is not a 40-hex revision");
  const expectLedger = sha256File(path.join(repoRoot, "rules/rule-ledger.csv"));
  const expectCorpus = corpusHash(repoRoot);
  const expectExp = sha256File(path.join(repoRoot, "engine/fixtures/rules-test-expectations.csv"));
  const expectHarness = harnessHash(repoRoot);
  if (meta.input_ledger_sha256 !== expectLedger) bad("stale or fabricated input_ledger_sha256 (recomputed " + expectLedger + ")");
  if (meta.input_corpus_hash !== expectCorpus) bad("stale or fabricated input_corpus_hash (recomputed " + expectCorpus + ")");
  if (meta.input_expectations_sha256 !== expectExp) bad("stale or fabricated input_expectations_sha256 (recomputed " + expectExp + ")");
  if (meta.input_harness_sha256 !== expectHarness) bad("stale or fabricated input_harness_sha256 (recomputed " + expectHarness + ")");
  if (meta.gate_command !== GATE_COMMAND) bad("meta.gate_command mismatch");
  if (!/^[0-9a-f]{64}$/.test(meta.candidate_digest || "")) bad("meta.candidate_digest missing or malformed");
  if (meta.baseline_gate_exit !== 0) bad("baseline gate was not green (exit " + meta.baseline_gate_exit + ")");
  if (meta.restore_gate_exit !== 0) bad("restored gate was not green (exit " + meta.restore_gate_exit + ")");
  if (meta.complete !== true) bad("matrix meta.complete is not true (campaign incomplete)");
  const pairs = livePairs(repoRoot);
  const expectations = readCsv(path.join(repoRoot, "engine/fixtures/rules-test-expectations.csv"));
  const seen = new Set();
  for (const row of rows) {
    const key = row.engine + ":" + row.rule;
    if (seen.has(key)) bad("duplicate row for " + key);
    seen.add(key);
  }
  for (const pair of pairs) {
    const key = pair.engine + ":" + pair.rule;
    if (!seen.has(key)) bad("missing row for " + key);
  }
  for (const row of rows) {
    const key = row.engine + ":" + row.rule;
    const pair = { engine: row.engine, rule: row.rule };
    if (!pairs.some((p) => p.engine === row.engine && p.rule === row.rule)) { bad(key + " is not a live ledger pair"); continue; }
    if (row.classification !== "killed") bad(key + " classification is " + row.classification + " (survivor/inconclusive blocks acceptance)");
    if (!Number.isInteger(row.exit_code) || row.exit_code === 0) bad(key + " exit_code must be a nonzero integer, got " + row.exit_code);
    if (row.base_revision !== meta.base_revision) bad(key + " base_revision mismatch");
    if (row.input_ledger_sha256 !== expectLedger || row.input_corpus_hash !== expectCorpus || row.input_expectations_sha256 !== expectExp || row.input_harness_sha256 !== expectHarness) bad(key + " input hashes do not match recomputed candidate inputs (stale evidence)");
    if (row.candidate_digest !== meta.candidate_digest) bad(key + " candidate_digest does not match meta candidate");
    if (!/^[0-9a-f]{64}$/.test(row.mutant_digest || "")) bad(key + " mutant_digest missing or malformed");
    if (row.mutant_digest === row.candidate_digest) bad(key + " mutant_digest equals candidate_digest (no mutation)");
    if (row.gate_command !== GATE_COMMAND) bad(key + " gate_command mismatch (driver must run the ordinary gate with no skip/weaken/test flag)");
    if (!row.mutation_diff || row.mutation_diff.trim() === "") bad(key + " mutation_diff empty");
    if (row.mutation_patch_sha256 !== sha256Text(row.mutation_diff || "")) bad(key + " mutation_patch_sha256 does not bind mutation_diff");
    if (row.engine === "java-lint" && !(row.mutation_diff || "").includes(row.rule)) bad(key + " mutation_diff does not name the target rule");
    if (row.engine === "error-prone" && !(row.mutation_diff || "").includes("return Description.NO_MATCH")) bad(key + " mutation_diff does not neutralize a checker body");
    if (row.engine === "ast-grep" && !(row.mutation_diff || "").includes("FbrGatesMutantNeverMatch044")) bad(key + " mutation_diff is not a no-match ast-grep rule");
    if (row.engine === "ast-grep" && !(row.mutation_diff || "").includes("id: " + row.rule)) bad(key + " mutation_diff does not preserve the rule id");
    const witness = witnessFor(repoRoot, expectations, pair);
    if (!witness) { bad(key + " has no recomputed witness"); continue; }
    if (row.witness_file !== witness.file) bad(key + " witness_file " + row.witness_file + " != recomputed " + witness.file);
    if (row.engine === "ast-grep") { if (!String(row.witness_lines || "").startsWith(witness.linesPrefix)) bad(key + " witness_lines mismatch"); }
    else { if (row.witness_lines !== witness.lines) bad(key + " witness_lines mismatch"); if (row.expected_finding !== witness.expected) bad(key + " expected_finding mismatch"); }
    if (!existsSync(path.join(repoRoot, row.witness_file))) bad(key + " witness file does not exist: " + row.witness_file);
    const excerpt = row.failure_excerpt || "";
    if (!excerpt.includes(row.rule)) bad(key + " failure_excerpt does not name the target rule (kill not attributed)");
    if (!excerpt.includes("FAIL") && !excerpt.includes("expected lines") && !excerpt.includes("Missing")) bad(key + " failure_excerpt does not show an oracle/gate failure context");
    if (row.engine !== "ast-grep" && !excerpt.includes(row.rule + " expected")) bad(key + " failure_excerpt does not show a missing expected finding for the target rule");
    if (!row.observed_missing) bad(key + " observed_missing empty");
    if (!Number.isInteger(row.duration_seconds) || !(row.duration_seconds > 0)) bad(key + " duration_seconds missing or non-positive");
  }
  if (rows.length !== pairs.length) bad("row count " + rows.length + " != live pair count " + pairs.length);
  if (problems.length !== 0) {
    console.error("mutation-verify: FAIL " + problems.length + " problem(s)");
    for (const p of problems.slice(0, 60)) console.error("  " + p);
    if (problems.length > 60) console.error("  ... and " + (problems.length - 60) + " more");
    return 1;
  }
  const counts = {};
  for (const r of rows) counts[r.engine] = (counts[r.engine] || 0) + 1;
  console.log("mutation-verify: ok pairs=" + rows.length + " " + JSON.stringify(counts) + " candidate=" + meta.candidate_digest);
  return 0;
}
try { process.exit(main()); } catch (e) { console.error("mutation-verify: FAIL " + (e.stack || String(e))); process.exit(1); }
