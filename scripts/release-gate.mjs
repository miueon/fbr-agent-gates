#!/usr/bin/env node
// Shared prepublish release gate (issue 040). One command, identical locally,
// in CI (release-dry-run and publish jobs), and for issue 044's mutation
// driver, which invokes this ordinary gate against candidate copies:
//   node scripts/release-gate.mjs DIST_DIR [--expect-manifest-digest HEX]
// Fail-closed: every check is mandatory. There is no skip or weaken option;
// --expect-manifest-digest only strengthens the pin. Candidate identity is
// sha256 digests only; file mtimes are never consulted. The gate never
// publishes and never mutates the candidate directory.
import { createHash } from "node:crypto";
import { chmodSync, cpSync, existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync } from "node:fs";
import { spawnSync } from "node:child_process";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";

const repoRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const ENGINES = ["ast-grep", "java-lint", "error-prone"];
const HOST_PLATFORM = {
  "linux-x64": "linux-x64-gnu",
  "linux-arm64": "linux-arm64-gnu",
  "darwin-x64": "darwin-x64",
  "darwin-arm64": "darwin-arm64",
  "win32-x64": "windows-x64",
}[process.platform + "-" + process.arch];

class GateFailure extends Error {}
function fail(message) { throw new GateFailure(message); }
function sha256HexOfFile(file) {
  return createHash("sha256").update(readFileSync(file)).digest("hex");
}
function runCommand(label, command, args, options) {
  const result = spawnSync(command, args, Object.assign({ encoding: "utf8", maxBuffer: 64 * 1024 * 1024 }, options));
  if (result.error) fail(label + ": cannot execute " + command + ": " + result.error.message);
  return result;
}
function parseGateArgs(argv) {
  let distDir = null;
  let expectDigest = null;
  for (let i = 0; i < argv.length; i++) {
    const arg = argv[i];
    if (arg === "--expect-manifest-digest" && i + 1 < argv.length) {
      expectDigest = argv[++i];
    } else if (arg.startsWith("--")) {
      fail("unknown option '" + arg + "'; the release gate has no skip or weaken options (only --expect-manifest-digest HEX strengthens it)");
    } else if (distDir === null) {
      distDir = arg;
    } else {
      fail("unexpected extra argument '" + arg + "'");
    }
  }
  if (distDir === null) fail("usage: node scripts/release-gate.mjs DIST_DIR [--expect-manifest-digest HEX]");
  if (expectDigest !== null && !/^[0-9a-f]{64}$/.test(expectDigest)) {
    fail("pinned manifest digest is not a sha256 hex value: '" + expectDigest + "'");
  }
  return { distDir: path.resolve(distDir), expectDigest };
}

function ledgerCounts() {
  const file = path.join(repoRoot, "rules", "rule-ledger.csv");
  if (!existsSync(file)) fail("rule ledger missing at " + file);
  const lines = readFileSync(file, "utf8").split("\n");
  const live = { "ast-grep": 0, "java-lint": 0, "error-prone": 0 };
  let total = 0;
  let retired = 0;
  for (let i = 1; i < lines.length; i++) {
    const line = lines[i];
    if (line.trim() === "") continue;
    const fields = line.split(",", 6);
    if (fields.length < 5) fail("malformed rule-ledger.csv row " + (i + 1) + ": " + line);
    const engine = fields[1];
    const status = fields[3];
    if (!ENGINES.includes(engine)) fail("rule-ledger.csv row " + (i + 1) + " names unknown engine '" + engine + "'");
    total++;
    if (status === "live") live[engine]++;
    else if (status === "retired") retired++;
    else fail("rule-ledger.csv row " + (i + 1) + " has unknown status '" + status + "'");
  }
  return { live, total, retired, liveTotal: live["ast-grep"] + live["java-lint"] + live["error-prone"] };
}

function parseManifest(distDir) {
  const file = path.join(distDir, "release-manifest");
  if (!existsSync(file)) fail("candidate asset missing: release-manifest in " + distDir);
  const lines = readFileSync(file, "utf8").replace(/\n$/, "").split("\n");
  const fields = new Map();
  for (const line of lines) {
    const eq = line.indexOf("=");
    if (eq <= 0) fail("malformed release-manifest line: '" + line + "'");
    fields.set(line.slice(0, eq), line.slice(eq + 1));
  }
  for (const key of ["gateVersion", "mainJarSha256", "corpusHash", "digest"]) {
    if (!fields.has(key)) fail("release-manifest missing field " + key);
  }
  return fields;
}

function parseSha256Sums(distDir) {
  const file = path.join(distDir, "SHA256SUMS");
  if (!existsSync(file)) fail("candidate asset missing: SHA256SUMS in " + distDir);
  const sums = new Map();
  for (const line of readFileSync(file, "utf8").split("\n")) {
    if (line.trim() === "") continue;
    const match = /^([0-9a-f]{64})  (.+)$/.exec(line);
    if (!match) fail("malformed SHA256SUMS line: '" + line + "'");
    sums.set(match[2], match[1]);
  }
  return sums;
}
function extractNativeBinary(nativeJarPath, platform, tempRoot) {
  const binaryName = platform.startsWith("windows-") ? "ast-grep.exe" : "ast-grep";
  const entry = "native/" + platform + "/" + binaryName;
  const extractDir = path.join(tempRoot, "extract-" + platform);
  mkdirSync(extractDir, { recursive: true });
  const result = runCommand("native extraction for " + platform, "jar", ["xf", nativeJarPath, entry], { cwd: extractDir });
  if (result.status !== 0) {
    fail("cannot extract native entry " + entry + " from " + path.basename(nativeJarPath) + " for platform " + platform + ": " + (result.stderr || "").trim());
  }
  const binaryPath = path.join(extractDir, entry);
  if (!existsSync(binaryPath)) fail("native asset missing: entry " + entry + " absent from " + path.basename(nativeJarPath));
  return binaryPath;
}

function packagedEnv(tempRoot) {
  const env = Object.assign({}, process.env, { FBR_GATES_HOME: path.join(tempRoot, "fbr-home") });
  delete env.FBR_GATES_AST_GREP;
  return env;
}

function onlyMatch(label, text, regex, what) {
  const match = regex.exec(text);
  if (!match) fail(label + ": expected output line missing (" + what + ")");
  return match;
}

function expectCount(label, actual, expected, what) {
  if (actual !== expected) fail(label + ": " + what + " count mismatch: expected " + expected + ", actual " + actual);
}
function runGate(tempRoot) {
  const args = parseGateArgs(process.argv.slice(2));
  const distDir = args.distDir;
  if (!existsSync(distDir)) fail("candidate directory missing: " + distDir);
  const verify = runCommand("manifest verification", process.execPath, [path.join(repoRoot, "scripts", "verify-manifest.mjs"), distDir], { cwd: repoRoot });
  if (verify.status !== 0) fail("release-manifest digest verification failed: " + ((verify.stderr || "") + (verify.stdout || "")).trim());
  const manifest = parseManifest(distDir);
  const digest = manifest.get("digest");
  if (args.expectDigest !== null && digest !== args.expectDigest) {
    fail("manifest digest mismatch: pinned expected " + args.expectDigest + ", actual " + digest);
  }
  const version = manifest.get("gateVersion");
  const mainJarName = "fbr-gates-" + version + ".jar";
  const mainJarPath = path.join(distDir, mainJarName);
  const platforms = [...manifest.keys()].filter((k) => k.startsWith("native:")).map((k) => k.slice("native:".length)).sort();
  if (platforms.length === 0) fail("release-manifest names no native platform assets");
  if (!HOST_PLATFORM || !platforms.includes(HOST_PLATFORM)) {
    fail("candidate has no native asset for host platform " + (HOST_PLATFORM || process.platform + "-" + process.arch) + " (manifest platforms: " + platforms.join(", ") + ")");
  }
  const nativeJarNames = platforms.map((p) => "fbr-gates-native-" + version + "-" + p + ".jar");
  const required = [mainJarName, ...nativeJarNames, "SHA256SUMS", "NOTICE", "release-manifest"];
  for (const name of required) {
    if (!existsSync(path.join(distDir, name))) fail("candidate asset missing: " + name + " in " + distDir);
  }
  const sums = parseSha256Sums(distDir);
  const actualSha = new Map();
  for (const name of required) {
    if (name === "SHA256SUMS") continue;
    if (!sums.has(name)) fail("SHA256SUMS has no entry for candidate asset " + name);
    const actual = sha256HexOfFile(path.join(distDir, name));
    actualSha.set(name, actual);
    if (actual !== sums.get(name)) {
      fail("checksum mismatch for " + name + ": SHA256SUMS expects " + sums.get(name) + ", actual sha256 " + actual + " (digest pinning; mtime never consulted)");
    }
  }
  if (actualSha.get(mainJarName) !== manifest.get("mainJarSha256")) {
    fail("main jar digest mismatch: release-manifest mainJarSha256=" + manifest.get("mainJarSha256") + ", actual sha256 " + actualSha.get(mainJarName));
  }
  const hostBinaries = {};
  for (const platform of platforms) {
    const jarName = "fbr-gates-native-" + version + "-" + platform + ".jar";
    const pinnedJar = manifest.get("native:" + platform);
    if (actualSha.get(jarName) !== pinnedJar) {
      fail("native jar digest mismatch for platform " + platform + ": release-manifest native:" + platform + "=" + pinnedJar + ", actual sha256 " + actualSha.get(jarName));
    }
    const binaryPath = extractNativeBinary(path.join(distDir, jarName), platform, tempRoot);
    const enginePin = manifest.get("engine:ast-grep-" + platform);
    if (!enginePin) fail("release-manifest missing engine pin engine:ast-grep-" + platform);
    const binarySha = sha256HexOfFile(binaryPath);
    if (binarySha !== enginePin) {
      fail("native binary digest mismatch for platform " + platform + ": release-manifest engine:ast-grep-" + platform + "=" + enginePin + ", actual sha256 " + binarySha);
    }
    hostBinaries[platform] = binaryPath;
  }
  console.log("release-gate: candidate digests verified (manifest digest " + digest + ", " + platforms.length + " native platforms)");
  const ledger = ledgerCounts();
  const tempBin = path.join(tempRoot, "bin");
  mkdirSync(tempBin, { recursive: true });
  const hostBinaryName = HOST_PLATFORM.startsWith("windows-") ? "ast-grep.exe" : "ast-grep";
  cpSync(hostBinaries[HOST_PLATFORM], path.join(tempBin, hostBinaryName));
  chmodSync(path.join(tempBin, hostBinaryName), 0o755);
  const oracleEnv = Object.assign({}, process.env, { PATH: tempBin + path.delimiter + (process.env.PATH || "") });
  const oracle = runCommand("rules-test oracle", "java", [
    path.join(repoRoot, "scripts", "rules-test.java"),
    "--candidate-jar", mainJarPath,
    "--candidate-jar-sha256", manifest.get("mainJarSha256"),
  ], { cwd: repoRoot, env: oracleEnv });
  process.stdout.write(oracle.stdout || "");
  if (oracle.stderr) process.stderr.write(oracle.stderr);
  if (oracle.status !== 0) fail("rules-test oracle failed against candidate " + mainJarName + " (exit " + oracle.status + "); see suite output above");
  const oracleOut = oracle.stdout || "";
  onlyMatch("rules-test oracle", oracleOut, /^attribution-probe: .*ok$/m, "attribution-probe ok line");
  const astGrepRules = Number(onlyMatch("rules-test oracle", oracleOut, /^ast-grep: (\d+) rules, (\d+) cases, ok$/m, "ast-grep ok line")[1]);
  const javaLintRules = Number(onlyMatch("rules-test oracle", oracleOut, /^java-lint: (\d+) rules, (\d+) files, (\d+) cases, ok \(uncovered: \)$/m, "java-lint ok line with empty uncovered")[1]);
  const errorProneRules = Number(onlyMatch("rules-test oracle", oracleOut, /^error-prone: (\d+) checks, (\d+) files, (\d+) cases, ok \(uncovered: \)$/m, "error-prone ok line with empty uncovered")[1]);
  const ledgerMatch = onlyMatch("rules-test oracle", oracleOut, /^rule-ledger: (\d+) rows, (\d+) live, (\d+) retired, ok/m, "rule-ledger ok line");
  expectCount("rules-test oracle", astGrepRules, ledger.live["ast-grep"], "ast-grep rules vs live ledger");
  expectCount("rules-test oracle", javaLintRules, ledger.live["java-lint"], "java-lint rules vs live ledger");
  expectCount("rules-test oracle", errorProneRules, ledger.live["error-prone"], "error-prone checks vs live ledger");
  expectCount("rules-test oracle", Number(ledgerMatch[1]), ledger.total, "ledger rows");
  expectCount("rules-test oracle", Number(ledgerMatch[2]), ledger.liveTotal, "ledger live rows");
  expectCount("rules-test oracle", Number(ledgerMatch[3]), ledger.retired, "ledger retired rows");
  const pkgEnv = packagedEnv(tempRoot);
  const listAll = runCommand("packaged rules list", "java", ["-jar", mainJarPath, "rules", "list"], { cwd: repoRoot, env: pkgEnv });
  if (listAll.status !== 0) fail("packaged rules list failed (exit " + listAll.status + "): " + (((listAll.stderr || "") + (listAll.stdout || "")).trim() || "no output"));
  const listSummary = onlyMatch("packaged rules list", listAll.stdout || "", /(\d+) rows, (\d+) live, (\d+) retired/, "counts summary line");
  expectCount("packaged rules list", Number(listSummary[1]), ledger.total, "packaged ledger rows vs source ledger");
  expectCount("packaged rules list", Number(listSummary[2]), ledger.liveTotal, "packaged ledger live rows vs source ledger");
  expectCount("packaged rules list", Number(listSummary[3]), ledger.retired, "packaged ledger retired rows vs source ledger");
  const packagedLive = {};
  for (const engine of ENGINES) {
    const filtered = runCommand("packaged rules list --engine " + engine, "java", ["-jar", mainJarPath, "rules", "list", "--engine", engine], { cwd: repoRoot, env: pkgEnv });
    if (filtered.status !== 0) fail("packaged rules list --engine " + engine + " failed (exit " + filtered.status + "): " + (((filtered.stderr || "") + (filtered.stdout || "")).trim() || "no output"));
    const summary = onlyMatch("packaged rules list --engine " + engine, filtered.stdout || "", /(\d+) rows, (\d+) live, (\d+) retired/, "counts summary line");
    packagedLive[engine] = Number(summary[2]);
    expectCount("packaged rules list", packagedLive[engine], ledger.live[engine], "packaged live " + engine + " rows vs source ledger");
  }
  const packagedTest = runCommand("packaged rules test", "java", ["-jar", mainJarPath, "rules", "test"], { cwd: repoRoot, env: pkgEnv });
  process.stdout.write(packagedTest.stdout || "");
  if (packagedTest.stderr) process.stderr.write(packagedTest.stderr);
  if (packagedTest.status !== 0) fail("packaged rules test failed against candidate " + mainJarName + " (exit " + packagedTest.status + "); native asset or packaged corpus failure, see output above");
  const packagedAstGrep = Number(onlyMatch("packaged rules test", packagedTest.stdout || "", /ast-grep: (\d+) rules, (\d+) cases, ok/, "packaged ast-grep ok line")[1]);
  expectCount("packaged rules test", packagedAstGrep, ledger.live["ast-grep"], "packaged ast-grep rules vs live ledger");
  console.log("release-gate: ast-grep expected=" + ledger.live["ast-grep"] + " executed=" + astGrepRules + " passed=" + astGrepRules + " skipped=0");
  console.log("release-gate: java-lint expected=" + ledger.live["java-lint"] + " executed=" + javaLintRules + " passed=" + javaLintRules + " skipped=0");
  console.log("release-gate: error-prone expected=" + ledger.live["error-prone"] + " executed=" + errorProneRules + " passed=" + errorProneRules + " skipped=0");
  console.log("release-gate: rule-ledger expected=" + ledger.total + " executed=" + Number(ledgerMatch[1]) + " passed=" + Number(ledgerMatch[1]) + " skipped=0");
  console.log("release-gate: packaged-rules-test expected=" + ledger.live["ast-grep"] + " executed=" + packagedAstGrep + " passed=" + packagedAstGrep + " skipped=0");
  console.log("release-gate: manifest-digest=" + digest);
  console.log("release-gate: ok (no-publish mode; zero publish side effects)");
}

let tempRoot = null;
try {
  tempRoot = mkdtempSync(path.join(os.tmpdir(), "fbr-gates-release-gate-"));
  runGate(tempRoot);
} catch (error) {
  if (tempRoot) rmSync(tempRoot, { recursive: true, force: true });
  console.error("release-gate: FAIL " + (error instanceof GateFailure ? error.message : (error.stack || String(error))));
  process.exit(1);
}
if (tempRoot) rmSync(tempRoot, { recursive: true, force: true });
