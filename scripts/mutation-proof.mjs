#!/usr/bin/env node
// Exhaustive single-rule mutation proof (issue 044, PRD-8 R3/R4).
// Enumerates every live (engine, rule) pair from rules/rule-ledger.csv, builds a fresh
// isolated mutant candidate per pair neutralizing only that detector, and runs the
// ordinary release gate (node scripts/release-gate.mjs DIST) with no skip, weaken, or
// test flag. KILLED requires a nonzero gate exit whose output names the target rule or
// witness fixture (the witness finding is missing). Exit 0 is SURVIVOR. Build failure,
// timeout, spawn failure, or an unrelated failure is INCONCLUSIVE and blocks closure.
// Mutations happen only in a scratch build copy; oracle files in this checkout are
// immutable inputs. Evidence is flushed to the matrix after every row.
import { createHash } from "node:crypto";
import { cpSync, existsSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { spawnSync } from "node:child_process";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";

const repoRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const GATE_COMMAND = "node scripts/release-gate.mjs [candidate-dist]";
const ENGINES = ["ast-grep", "error-prone", "java-lint"];
const NEVER_CLASS = "FbrGatesMutantNeverMatch044";
const greater = (a, b) => a > b;
const less = (a, b) => a !== b && !greater(a, b);
const cmpStr = (a, b) => (a === b ? 0 : greater(a, b) ? 1 : -1);

function sha256Hex(bytes) { return createHash("sha256").update(bytes).digest("hex"); }
function sha256File(file) { return sha256Hex(readFileSync(file)); }
function sha256Text(text) { return sha256Hex(Buffer.from(text, "utf8")); }
function fail(msg) { throw new Error(msg); }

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
function corpusEntries(root, overrides) {
  const files = [path.join(root, "rules/sgconfig.yml"), ...collectFiles(path.join(root, "rules/sg_rules"))];
  const entries = files.map((file) => {
    const rel = path.relative(root, file).split(path.sep).join("/").replace(/^rules\//, "");
    const bytes = overrides && overrides.has(rel) ? overrides.get(rel) : readFileSync(file);
    return { relative: rel, bytes };
  });
  entries.sort((a, b) => cmpStr(a.relative, b.relative));
  return entries;
}
function corpusHash(root, overrides) {
  const digest = createHash("sha256");
  for (const entry of corpusEntries(root, overrides)) {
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
    const text = readFileSync(path.join(root, file), "utf8");
    let section = ""; let invalid = 0;
    for (const line of text.split("\n")) {
      if (line === "invalid:") section = "invalid";
      else if (line === "valid:") section = "valid";
      else if (section === "invalid" && line.startsWith("  -")) invalid++;
    }
    return { file, lines: "invalid x" + invalid, expected: pair.rule + " invalid-case finding(s) in " + file };
  }
  const kindRank = { positive: 0, support: 1, collateral: 2, defect: 3 };
  const cands = expectations.filter((r) => r.engine === pair.engine && r.rule === pair.rule && r.lines !== "" && r.lines !== "-");
  cands.sort((a, b) => {
    const ka = kindRank[a.kind] === undefined ? 9 : kindRank[a.kind];
    const kb = kindRank[b.kind] === undefined ? 9 : kindRank[b.kind];
    return ka - kb || cmpStr(a.file, b.file) || cmpStr(a.lines, b.lines);
  });
  if (cands.length === 0) fail("no witness expectation for " + pair.engine + " " + pair.rule);
  const w = cands[0];
  return { file: "engine/fixtures/" + pair.engine + "/" + w.file, lines: w.lines, expected: w.file + " rule " + pair.rule + " lines [" + w.lines.split(";").join(", ") + "] (" + w.kind + ")" };
}
function runCaptured(command, args, options) {
  const started = Date.now();
  const result = spawnSync(command, args, Object.assign({ encoding: "utf8", maxBuffer: 256 * 1024 * 1024 }, options));
  const duration = Math.round((Date.now() - started) / 1000);
  return {
    status: result.status === null || result.status === undefined ? -1 : result.status,
    stdout: result.stdout || "",
    stderr: result.stderr || "",
    error: result.error || null,
    timedOut: Boolean(result.error && result.error.code === "ETIMEDOUT"),
    duration,
  };
}
function runGate(distDir, timeoutMs) {
  return runCaptured(process.execPath, [path.join(repoRoot, "scripts/release-gate.mjs"), distDir], { cwd: repoRoot, timeout: timeoutMs, env: process.env });
}
function relevantLines(output, pair, witnessBase) {
  const lines = output.split("\n");
  const hits = lines.filter((l) => l.includes(pair.rule) || l.includes(witnessBase) || l.includes("FAIL"));
  return hits.slice(0, 8).join("\n").slice(0, 900);
}
function classify(pair, witness, gateRun) {
  const output = gateRun.stdout + "\n" + gateRun.stderr;
  const witnessBase = path.basename(witness.file);
  const excerpt = relevantLines(output, pair, witnessBase);
  if (gateRun.timedOut || gateRun.error) return { classification: "inconclusive", excerpt: excerpt || String(gateRun.error) };
  if (gateRun.status === 0) return { classification: "survivor", excerpt: excerpt || "gate exited 0" };
  const unrelated = /checksum mismatch|manifest digest mismatch|candidate asset missing|release-manifest missing|native binary digest mismatch|main jar digest mismatch/.test(output);
  const naming = output.split("\n").some((l) => (l.includes(pair.rule) && (l.includes(witnessBase) || l.includes("FAIL") || l.includes("expected"))) || (l.includes(pair.rule) && pair.engine === "ast-grep"));
  if (unrelated && !naming) return { classification: "inconclusive", excerpt };
  if (naming) return { classification: "killed", excerpt };
  return { classification: "inconclusive", excerpt };
}
function parseManifest(distDir) {
  const text = readFileSync(path.join(distDir, "release-manifest"), "utf8");
  const fields = new Map();
  for (const line of text.replace(/\n$/, "").split("\n")) {
    const eq = line.indexOf("=");
    if (eq > 0) fields.set(line.slice(0, eq), line.slice(eq + 1));
  }
  return fields;
}
function canonicalManifest(manifest) {
  const lines = ["gateVersion=" + manifest.gateVersion, "mainJarSha256=" + manifest.mainJarSha256, "corpusHash=" + manifest.corpusHash];
  for (const p of Object.keys(manifest.nativeSha256ByPlatform).sort()) lines.push("native:" + p + "=" + manifest.nativeSha256ByPlatform[p]);
  for (const n of Object.keys(manifest.embeddedEngineHashes).sort()) lines.push("engine:" + n + "=" + manifest.embeddedEngineHashes[n]);
  return lines.join("\n");
}
function writeMatrixAtomic(matrixPath, matrix) {
  const tmp = matrixPath + ".tmp";
  writeFileSync(tmp, JSON.stringify(matrix, null, 2) + "\n");
  renameSync(tmp, matrixPath);
}
function createBuildCopy() {
  const buildCopy = mkdtempSync(path.join(os.tmpdir(), "fbrgates-044-build-"));
  const excludedTop = new Set([".git", ".bleep", ".bsp", "dist", "bleep.yaml"]);
  cpSync(repoRoot, buildCopy, {
    recursive: true,
    filter: (src) => {
      const rel = path.relative(repoRoot, src);
      if (rel === "") return true;
      const parts = rel.split(path.sep);
      if (parts.length === 1 && excludedTop.has(parts[0])) return false;
      if (parts.includes("target")) return false;
      if (parts.includes("node_modules")) return false;
      return true;
    },
  });
  return buildCopy;
}
function runReleaseAssets(buildCopy, timeoutMs) {
  return runCaptured(process.execPath, [path.join(buildCopy, "scripts/root-bleep.mjs"), "release-assets"], { cwd: buildCopy, timeout: timeoutMs, env: process.env });
}
function assertPristineFile(buildCopy, rel) {
  const pristine = readFileSync(path.join(repoRoot, rel));
  const copy = readFileSync(path.join(buildCopy, rel));
  if (!pristine.equals(copy)) fail("build copy not pristine for " + rel);
}
function restoreFile(buildCopy, rel) {
  writeFileSync(path.join(buildCopy, rel), readFileSync(path.join(repoRoot, rel)));
  assertPristineFile(buildCopy, rel);
}
function epCatalog() {
  const text = readFileSync(path.join(repoRoot, "modules/engine/src/main/scala/com/mylocal/errorprone/ErrorProneLocal.scala"), "utf8");
  const map = new Map();
  for (const block of text.split("ErrorProneRuleDef(")) {
    const dm = /displayId = "([^"]+)"/.exec(block);
    const cm = /checkerClass = classOf\[(\w+)\]/.exec(block);
    if (dm && cm) map.set(dm[1], cm[1]);
  }
  return map;
}
function findCheckerFile(checkerName) {
  const dir = path.join(repoRoot, "modules/engine/src/main/scala/com/mylocal/errorprone");
  for (const file of readdirSync(dir).filter((n) => n.endsWith(".scala"))) {
    const text = readFileSync(path.join(dir, file), "utf8");
    if (new RegExp("^class " + checkerName + " \\\\b", "m").test(text) || new RegExp("^class " + checkerName + "$", "m").test(text) || text.includes("class " + checkerName + " extends") || text.includes("class " + checkerName + "\n")) return path.relative(repoRoot, path.join(dir, file));
  }
  fail("checker class not found: " + checkerName);
}
function neutralizeEpChecker(text, checkerName) {
  const lines = text.split("\n");
  let start = -1;
  for (let i = 0; i !== lines.length; i++) { if (lines[i].startsWith("class " + checkerName)) { start = i; break; } }
  if (start === -1) fail("checker class line not found: " + checkerName);
  let end = lines.length;
  for (let i = start + 1; i !== lines.length; i++) {
    if (/^(final )?(class|object|enum|trait) /.test(lines[i])) { end = i; break; }
  }
  const out = []; const diffs = []; let insertions = 0;
  for (let i = 0; i !== lines.length; i++) {
    out.push(lines[i]);
    if (i >= start && less(i, end) && /^\s*override def match\w+\(/.test(lines[i])) {
      if (!lines[i].trimEnd().endsWith("=")) fail("match signature not single-line for " + checkerName + " line " + (i + 1));
      out.push("    return Description.NO_MATCH");
      diffs.push(lines[i] + "\n    return Description.NO_MATCH  // inserted (mutation-proof 044)");
      insertions++;
    }
  }
  if (insertions === 0) fail("no match method neutralized for " + checkerName);
  return { text: out.join("\n"), diffs, insertions };
}
function neutralizeJavaLint(text, ruleId) {
  const needle = "rule => rule.scan(context, fileIndex, semanticMemoOpt)";
  const replacement = "rule => if rule.id == \"" + ruleId + "\" then Seq.empty[LintFinding] else rule.scan(context, fileIndex, semanticMemoOpt)";
  const occurrences = text.split(needle).length - 1;
  if (occurrences !== 1) fail("expected one scanRules needle, found " + occurrences);
  return { text: text.replace(needle, replacement), diff: "-    " + needle + "\n+    " + replacement };
}
function neutralAstGrepRule(pristineText, ruleId) {
  let language = "Java"; let severity = "error";
  for (const line of pristineText.split("\n")) {
    if (line.startsWith("language:")) language = line.slice("language:".length).trim();
    if (line.startsWith("severity:")) severity = line.slice("severity:".length).trim();
  }
  language = language.charAt(0).toUpperCase() + language.slice(1);
  return "id: " + ruleId + "\nlanguage: " + language + "\nseverity: " + severity + "\nmessage: |\n  Neutralized by mutation-proof (issue 044): detection disabled for this candidate only.\n\nrule:\n  pattern: class " + NEVER_CLASS + " { }\n";
}
function astGrepMutantDist(baselineDist, pair, ruleBytes) {
  const manifest = parseManifest(baselineDist);
  const version = manifest.get("gateVersion");
  const mainJarName = "fbr-gates-" + version + ".jar";
  const distDir = mkdtempSync(path.join(os.tmpdir(), "fbrgates-044-mutant-"));
  cpSync(baselineDist, distDir, { recursive: true });
  const mainJar = path.join(distDir, mainJarName);
  const listing = runCaptured("jar", ["tf", mainJar], { cwd: repoRoot });
  const entry = "sg_rules/" + pair.rule + ".sg.yaml";
  if (!listing.stdout.split("\n").includes(entry)) fail("jar entry missing: " + entry);
  const staging = mkdtempSync(path.join(os.tmpdir(), "fbrgates-044-stage-"));
  mkdirSync(path.join(staging, "sg_rules"), { recursive: true });
  writeFileSync(path.join(staging, entry), ruleBytes);
  const upd = runCaptured("jar", ["uf", mainJar, "-C", staging, entry], { cwd: repoRoot });
  rmSync(staging, { recursive: true, force: true });
  if (upd.status !== 0) fail("jar update failed: " + upd.stderr);
  const nativeBy = {}; const engineBy = {};
  for (const [k, v] of manifest) { if (k.startsWith("native:")) nativeBy[k.slice(7)] = v; if (k.startsWith("engine:")) engineBy[k.slice(7)] = v; }
  const overrides = new Map([[entry, ruleBytes]]);
  const mutantManifest = { gateVersion: version, mainJarSha256: sha256File(mainJar), corpusHash: corpusHash(repoRoot, overrides), nativeSha256ByPlatform: nativeBy, embeddedEngineHashes: engineBy };
  const canonical = canonicalManifest(mutantManifest);
  const digest = sha256Text(canonical);
  writeFileSync(path.join(distDir, "release-manifest"), canonical + "\ndigest=" + digest + "\n");
  const assetNames = readFileSync(path.join(distDir, "SHA256SUMS"), "utf8").split("\n").filter((l) => l.trim() !== "").map((l) => l.slice(66));
  const newSums = assetNames.map((name) => sha256File(path.join(distDir, name)) + "  " + name);
  writeFileSync(path.join(distDir, "SHA256SUMS"), newSums.join("\n") + "\n");
  return { distDir, digest };
}
function makeRow(meta, pair, witness, mutationFile, diff, mutantDigest, gateRun, verdict) {
  return {
    base_revision: meta.base_revision,
    input_ledger_sha256: meta.input_ledger_sha256,
    input_corpus_hash: meta.input_corpus_hash,
    input_expectations_sha256: meta.input_expectations_sha256,
    input_harness_sha256: meta.input_harness_sha256,
    engine: pair.engine,
    rule: pair.rule,
    mutation_file: mutationFile,
    mutation_diff: diff,
    mutation_patch_sha256: sha256Text(diff),
    candidate_digest: meta.candidate_digest,
    mutant_digest: mutantDigest,
    gate_command: GATE_COMMAND,
    witness_file: witness.file,
    witness_lines: witness.lines,
    expected_finding: witness.expected,
    observed_missing: gateRun.status === 0 ? "" : verdict.excerpt.split("\n")[0] || "",
    exit_code: gateRun.status,
    classification: verdict.classification,
    failure_excerpt: verdict.excerpt,
    duration_seconds: gateRun.duration,
  };
}
function parseArgs(argv) {
  const opts = { matrix: path.join(repoRoot, "scripts/mutation-matrix.json"), only: [], engine: null, limit: null, offset: 0, gateTimeoutMs: 600000, buildTimeoutMs: 1200000, keepBuildCopy: false, keepDists: false };
  for (let i = 0; i !== argv.length; i++) {
    const a = argv[i];
    if (a === "--matrix") opts.matrix = path.resolve(argv[++i]);
    else if (a === "--only") opts.only.push(argv[++i]);
    else if (a === "--engine") opts.engine = argv[++i];
    else if (a === "--limit") opts.limit = Number(argv[++i]);
    else if (a === "--offset") opts.offset = Number(argv[++i]);
    else if (a === "--gate-timeout-ms") opts.gateTimeoutMs = Number(argv[++i]);
    else if (a === "--keep-build-copy") opts.keepBuildCopy = true;
    else if (a === "--keep-dists") opts.keepDists = true;
    else fail("unknown option " + a);
  }
  return opts;
}
function main() {
  const opts = parseArgs(process.argv.slice(2));
  const allPairs = livePairs(repoRoot);
  let selected = allPairs.filter((p) => (opts.engine === null || p.engine === opts.engine) && (opts.only.length === 0 || opts.only.includes(p.engine + ":" + p.rule)));
  selected = selected.slice(opts.offset, opts.limit === null ? undefined : opts.offset + opts.limit);
  const expectations = readCsv(path.join(repoRoot, "engine/fixtures/rules-test-expectations.csv"));
  const head = runCaptured("git", ["rev-parse", "HEAD"], { cwd: repoRoot });
  if (head.status !== 0) fail("cannot read git HEAD: " + head.stderr);
  const inputMeta = {
    schema: "fbrgates.mutation-matrix/v1",
    base_revision: head.stdout.trim(),
    gate_version: readFileSync(path.join(repoRoot, "VERSION"), "utf8").trim(),
    input_ledger_sha256: sha256File(path.join(repoRoot, "rules/rule-ledger.csv")),
    input_corpus_hash: corpusHash(repoRoot, null),
    input_expectations_sha256: sha256File(path.join(repoRoot, "engine/fixtures/rules-test-expectations.csv")),
    input_harness_sha256: harnessHash(repoRoot),
    candidate_digest: null,
    baseline_gate_exit: null,
    restore_gate_exit: null,
    gate_command: GATE_COMMAND,
    expected_counts: {},
    complete: false,
  };
  for (const e of ENGINES) inputMeta.expected_counts[e] = allPairs.filter((p) => p.engine === e).length;
  let matrix;
  if (existsSync(opts.matrix)) {
    const existing = JSON.parse(readFileSync(opts.matrix, "utf8"));
    const m = existing.meta || {};
    const sameInputs = m.input_ledger_sha256 === inputMeta.input_ledger_sha256 && m.input_corpus_hash === inputMeta.input_corpus_hash && m.input_expectations_sha256 === inputMeta.input_expectations_sha256 && m.input_harness_sha256 === inputMeta.input_harness_sha256 && m.base_revision === inputMeta.base_revision;
    matrix = sameInputs ? existing : fail("existing matrix inputs do not match current inputs; refusing to reuse") || existing;
    if (!Array.isArray(matrix.rows)) matrix.rows = [];
  } else {
    matrix = { meta: Object.assign({}, inputMeta), rows: [] };
  }
  const startedAt = Date.now();
  const buildCopy = createBuildCopy();
  console.log("[044] build copy " + buildCopy);
  let selectedOk = true;
  try {
    const baselineBuild = runReleaseAssets(buildCopy, opts.buildTimeoutMs);
    if (baselineBuild.status !== 0) fail("baseline release-assets failed (exit " + baselineBuild.status + "): " + (baselineBuild.stdout + baselineBuild.stderr).slice(-1500));
    const baselineGate = runGate(path.join(buildCopy, "dist"), opts.gateTimeoutMs);
    matrix.meta.candidate_digest = parseManifest(path.join(buildCopy, "dist")).get("digest");
    matrix.meta.baseline_gate_exit = baselineGate.status;
    matrix.meta.base_revision = inputMeta.base_revision;
    matrix.meta.input_ledger_sha256 = inputMeta.input_ledger_sha256;
    matrix.meta.input_corpus_hash = inputMeta.input_corpus_hash;
    matrix.meta.input_expectations_sha256 = inputMeta.input_expectations_sha256;
    matrix.meta.input_harness_sha256 = inputMeta.input_harness_sha256;
    matrix.meta.gate_version = inputMeta.gate_version;
    matrix.meta.expected_counts = inputMeta.expected_counts;
    matrix.meta.gate_command = GATE_COMMAND;
    if (baselineGate.status !== 0) fail("baseline gate not green (exit " + baselineGate.status + "); campaign aborted: " + (baselineGate.stdout + baselineGate.stderr).slice(-1500));
    cpSync(path.join(buildCopy, "dist"), path.join(buildCopy, "baseline-dist"), { recursive: true });
    console.log("[044] baseline green candidate=" + matrix.meta.candidate_digest);
    writeMatrixAtomic(opts.matrix, matrix);
    const catalog = epCatalog();
    let index = 0;
    for (const pair of selected) {
      index++;
      const existingRow = matrix.rows.find((r) => r.engine === pair.engine && r.rule === pair.rule && r.classification === "killed" && r.candidate_digest === matrix.meta.candidate_digest);
      if (existingRow) { console.log("[044] skip killed " + pair.engine + " " + pair.rule); continue; }
      const witness = witnessFor(repoRoot, expectations, pair);
      let row;
      if (pair.engine === "ast-grep") {
        const rel = "rules/sg_rules/" + pair.rule + ".sg.yaml";
        const ruleBytes = Buffer.from(neutralAstGrepRule(readFileSync(path.join(repoRoot, rel), "utf8"), pair.rule), "utf8");
        const made = astGrepMutantDist(path.join(buildCopy, "baseline-dist"), pair, ruleBytes);
        const gateRun = runGate(made.distDir, opts.gateTimeoutMs);
        const verdict = classify(pair, witness, gateRun);
        row = makeRow(matrix.meta, pair, witness, rel, ruleBytes.toString("utf8"), made.digest, gateRun, verdict);
        if (!opts.keepDists) rmSync(made.distDir, { recursive: true, force: true });
      } else if (pair.engine === "error-prone") {
        const checker = catalog.get(pair.rule);
        if (!checker) fail("no EP checker for " + pair.rule);
        const rel = findCheckerFile(checker);
        assertPristineFile(buildCopy, rel);
        const neutral = neutralizeEpChecker(readFileSync(path.join(buildCopy, rel), "utf8"), checker);
        writeFileSync(path.join(buildCopy, rel), neutral.text);
        const buildRun = runReleaseAssets(buildCopy, opts.buildTimeoutMs);
        restoreFile(buildCopy, rel);
        const diff = rel + " checker " + checker + " x" + neutral.insertions + "\n" + neutral.diffs.join("\n");
        if (buildRun.status !== 0) {
          const gateRun = { status: -2, stdout: buildRun.stdout, stderr: buildRun.stderr, error: null, timedOut: buildRun.timedOut, duration: buildRun.duration };
          row = makeRow(matrix.meta, pair, witness, rel, diff, "", gateRun, { classification: "inconclusive", excerpt: relevantLines(gateRun.stdout + gateRun.stderr, pair, path.basename(witness.file)) || "build failed exit " + buildRun.status });
        } else {
          const gateRun = runGate(path.join(buildCopy, "dist"), opts.gateTimeoutMs);
          gateRun.duration += buildRun.duration;
          row = makeRow(matrix.meta, pair, witness, rel, diff, parseManifest(path.join(buildCopy, "dist")).get("digest"), gateRun, classify(pair, witness, gateRun));
        }
      } else {
        const rel = "modules/engine/src/main/scala/com/mylocal/linter/JavaLint.scala";
        assertPristineFile(buildCopy, rel);
        const neutral = neutralizeJavaLint(readFileSync(path.join(buildCopy, rel), "utf8"), pair.rule);
        writeFileSync(path.join(buildCopy, rel), neutral.text);
        const buildRun = runReleaseAssets(buildCopy, opts.buildTimeoutMs);
        restoreFile(buildCopy, rel);
        if (buildRun.status !== 0) {
          const gateRun = { status: -2, stdout: buildRun.stdout, stderr: buildRun.stderr, error: null, timedOut: buildRun.timedOut, duration: buildRun.duration };
          row = makeRow(matrix.meta, pair, witness, rel, neutral.diff, "", gateRun, { classification: "inconclusive", excerpt: relevantLines(gateRun.stdout + gateRun.stderr, pair, path.basename(witness.file)) || "build failed exit " + buildRun.status });
        } else {
          const gateRun = runGate(path.join(buildCopy, "dist"), opts.gateTimeoutMs);
          gateRun.duration += buildRun.duration;
          row = makeRow(matrix.meta, pair, witness, rel, neutral.diff, parseManifest(path.join(buildCopy, "dist")).get("digest"), gateRun, classify(pair, witness, gateRun));
        }
      }
      matrix.rows = matrix.rows.filter((r) => !(r.engine === pair.engine && r.rule === pair.rule));
      matrix.rows.push(row);
      writeMatrixAtomic(opts.matrix, matrix);
      if (row.classification !== "killed") selectedOk = false;
      console.log("[044] (" + index + "/" + selected.length + ") " + pair.engine + " " + pair.rule + " " + row.classification + " exit=" + row.exit_code + " dur=" + row.duration_seconds + "s");
    }
    const restoreBuild = runReleaseAssets(buildCopy, opts.buildTimeoutMs);
    if (restoreBuild.status !== 0) fail("restore release-assets failed (exit " + restoreBuild.status + ")");
    const restoreGate = runGate(path.join(buildCopy, "dist"), opts.gateTimeoutMs);
    matrix.meta.restore_gate_exit = restoreGate.status;
    if (restoreGate.status !== 0) selectedOk = false;
  } finally {
    if (!opts.keepBuildCopy) rmSync(buildCopy, { recursive: true, force: true });
    else console.log("[044] kept build copy " + buildCopy);
  }
  const covered = new Set(matrix.rows.map((r) => r.engine + ":" + r.rule));
  matrix.meta.complete = allPairs.every((p) => covered.has(p.engine + ":" + p.rule));
  matrix.meta.last_run_wall_clock_seconds = Math.round((Date.now() - startedAt) / 1000);
  const counts = {};
  for (const r of matrix.rows) { counts[r.engine] = counts[r.engine] || {}; counts[r.engine][r.classification] = (counts[r.engine][r.classification] || 0) + 1; }
  matrix.meta.classification_counts = counts;
  writeMatrixAtomic(opts.matrix, matrix);
  console.log("[044] complete=" + matrix.meta.complete + " counts=" + JSON.stringify(counts) + " restore_exit=" + matrix.meta.restore_gate_exit);
  return selectedOk ? 0 : 1;
}
try { process.exit(main()); } catch (e) { console.error("[044] FAIL " + (e.stack || String(e))); process.exit(2); }
