#!/usr/bin/env node
import { spawnSync } from "node:child_process";
import { existsSync, mkdtempSync, readdirSync, readFileSync, rmSync, statSync } from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";

const repoRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const SCALAFIX_CLI_VERSION = "0.14.7";
const SCALAFIX_SCALA_VERSION = "3.9.0";
const SCALAFMT_VERSION = "3.8.6";
const PINNED_BLEEP_VERSION = "1.0.0-RC2";
const LINT_PROJECTS = ["engine", "rules", "cli", "cli-test"];
const ALL_COMPILE_PROJECTS = [...LINT_PROJECTS, "lint-rules"];

const EXCLUSIONS = [
  ["glob:**/target/**", "generated build output"],
  ["glob:**/.bleep/**", "generated Bleep state"],
  ["glob:**/build/**", "generated build output"],
  ["glob:**/dist/**", "generated release assets"],
  ["glob:**/native/**", "downloaded engine binaries, gitignored"],
  ["glob:**/lint/scalafix-rules/**", "scalafix rule implementations (vendored + Gates-owned rules); Scala 2.13 runtime code, not lint target code"],
  ["glob:**/engine/fixtures/**", "intentionally invalid fixture inputs"],
  ["glob:**/rules/test/**", "intentionally invalid rule-fixture inputs"],
  ["glob:**/modules/cli/src/test/resources/**", "intentionally invalid fixture inputs"],
  ["glob:**/fixtures/**", "intentionally invalid fixture inputs"],
];

class Refusal extends Error {
  constructor(message) {
    super(message);
    this.code = 2;
  }
}

function rel(absPath) {
  const relative = path.relative(repoRoot, absPath);
  return relative.startsWith("..") ? absPath : relative.split(path.sep).join("/");
}

function singleLine(text) {
  return String(text).replace(/\s+/g, " ").trim().slice(0, 300);
}

function runCaptured(command, args) {
  const result = spawnSync(command, args, {
    cwd: repoRoot,
    encoding: "utf8",
    env: { ...process.env },
    maxBuffer: 64 * 1024 * 1024,
  });
  if (result.error) {
    throw new Refusal(`lint: failed to run ${command}: ${result.error.message}`);
  }
  return { status: result.status ?? 1, stdout: result.stdout ?? "", stderr: result.stderr ?? "" };
}

function firstExisting(candidates) {
  return candidates.find((candidate) => candidate && existsSync(candidate)) ?? null;
}

function resolveCoursier() {
  const fromEnv = process.env.CS_BIN;
  if (fromEnv) {
    if (!existsSync(fromEnv)) throw new Refusal(`lint: CS_BIN=${fromEnv} does not exist; coursier is required (set CS_BIN to a pinned cs binary)`);
    return fromEnv;
  }
  return firstExisting([path.join(os.homedir(), ".local/share/coursier/bin/cs")]) ?? "cs";
}

function resolveScalafmt(csBin) {
  const fromEnv = process.env.SCALAFMT_BIN;
  if (fromEnv) {
    if (!existsSync(fromEnv)) throw new Refusal(`lint: SCALAFMT_BIN=${fromEnv} does not exist; scalafmt ${SCALAFMT_VERSION} is required (install pinned scalafmt or unset SCALAFMT_BIN to use the coursier pin)`);
    return { kind: "bin", command: fromEnv };
  }
  const local = firstExisting([path.join(os.homedir(), ".local/bin/scalafmt")]);
  if (local) return { kind: "bin", command: local };
  return { kind: "cs-launch", command: csBin };
}

function resolveScalafix(csBin) {
  const fromEnv = process.env.SCALAFIX_BIN;
  if (fromEnv) {
    if (!existsSync(fromEnv)) throw new Refusal(`lint: SCALAFIX_BIN=${fromEnv} does not exist; scalafix-cli ${SCALAFIX_CLI_VERSION} is required (set SCALAFIX_BIN to a pinned scalafix binary or unset it to use the coursier pin)`);
    return { kind: "bin", command: fromEnv };
  }
  return { kind: "cs-launch", command: csBin };
}

function scalafmtArgs(resolved, modeArgs) {
  if (resolved.kind === "bin") return [resolved.command, ...modeArgs];
  return [resolved.command, "launch", `org.scalameta:scalafmt-cli_2.13:${SCALAFMT_VERSION}`, "--", ...modeArgs];
}

function scalafixArgs(resolved, cliArgs) {
  if (resolved.kind === "bin") return [resolved.command, ...cliArgs];
  return [resolved.command, "launch", `ch.epfl.scala:scalafix-cli_3.8.4:${SCALAFIX_CLI_VERSION}`, "-M", "scalafix.cli.Cli", "--", ...cliArgs];
}

function parseDefinition() {
  const definition = readFileSync(path.join(repoRoot, "bleep.definition.yaml"), "utf8");
  const projects = {};
  const blockPattern = /^  ([\w-]+):\n((?:[^\n]*\n)*?)(?=^  [\w-]+:|$(?![\s\S]))/gm;
  let match;
  while ((match = blockPattern.exec(definition)) !== null) {
    const [, name, block] = match;
    const folderM = /^\s*folder: (\S+)/m.exec(block);
    const sourcesM = /^\s*sources: \[([^\]]*)\]/m.exec(block);
    const depsM = /^\s*dependencies: \[([^\]]*)\]/m.exec(block);
    const dependsM = /^\s*dependsOn: \[([^\]]*)\]/m.exec(block);
    const splitList = (raw) => (raw ? raw.split(",").map((s) => s.trim()).filter(Boolean) : []);
    projects[name] = {
      folder: folderM ? folderM[1] : null,
      sources: splitList(sourcesM?.[1]),
      dependencies: splitList(depsM?.[1]),
      dependsOn: splitList(dependsM?.[1]),
    };
  }
  return projects;
}

function projectSourceDirs(projects, project) {
  const info = projects[project];
  if (!info?.folder) throw new Refusal(`lint: project ${project} has no folder in bleep.definition.yaml`);
  const folderAbs = path.resolve(repoRoot, info.folder);
  return info.sources.map((entry) => path.resolve(folderAbs, entry));
}

function collectCoords(projects, fromProject) {
  const coords = [];
  const queue = [fromProject];
  const seen = new Set();
  while (queue.length !== 0) {
    const current = queue.shift();
    if (seen.has(current)) continue;
    seen.add(current);
    const info = projects[current];
    if (!info) continue;
    for (const dep of info.dependencies) {
      const scoped = /^([\w.-]+)::([\w.-]+):([\w.+-]+)$/.exec(dep);
      coords.push(scoped ? `${scoped[1]}:${scoped[2]}_3:${scoped[3]}` : dep);
    }
    queue.push(...info.dependsOn);
  }
  return [...new Set(coords)];
}

function walkFiles(dir, suffix) {
  if (!existsSync(dir)) return [];
  const out = [];
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const full = path.join(dir, entry.name);
    if (entry.isDirectory()) out.push(...walkFiles(full, suffix));
    else if (entry.isFile() && entry.name.endsWith(suffix)) out.push(full);
  }
  return out.sort();
}

function ownedScalaFiles(projects) {
  const byProject = new Map();
  for (const project of LINT_PROJECTS) {
    const files = projectSourceDirs(projects, project).flatMap((dir) => walkFiles(dir, ".scala"));
    byProject.set(project, [...new Set(files)].sort());
  }
  return byProject;
}

function ownedJavaFiles() {
  return walkFiles(path.join(repoRoot, "scripts"), ".java").sort();
}

function ownedJsFiles() {
  return walkFiles(path.join(repoRoot, "scripts"), ".mjs").sort();
}

function classesDir(project) {
  return path.join(repoRoot, ".bleep/projects", project, "builds/normal/classes");
}

function projectClasspathDirs(project) {
  const base = path.join(repoRoot, ".bleep/projects", project, "builds/normal");
  return [path.join(base, "classes"), path.join(base, "test-classes")].filter((dir) => existsSync(dir));
}

function projectClosure(projects, project) {
  const seen = [];
  const queue = [project];
  while (queue.length !== 0) {
    const current = queue.shift();
    if (seen.includes(current)) continue;
    seen.push(current);
    queue.push(...(projects[current]?.dependsOn ?? []));
  }
  return seen;
}

const depJarCache = new Map();
function depJars(csBin, projects, project) {
  if (depJarCache.has(project)) return depJarCache.get(project);
  const coords = collectCoords(projects, project);
  let jars = [];
  if (coords.length !== 0) {
    const fetched = runCaptured(csBin, ["fetch", ...coords]);
    if (fetched.status !== 0) {
      throw new Refusal(`lint: coursier fetch failed for ${project} dependencies: ${singleLine(fetched.stderr)}`);
    }
    jars = fetched.stdout.split("\n").map((line) => line.trim()).filter(Boolean);
  }
  depJarCache.set(project, jars);
  return jars;
}

const diagnostics = [];
const toolFailures = [];

function addDiagnostic(lang, rule, severity, absPath, line, col, message) {
  diagnostics.push({ lang, rule, severity, path: rel(absPath), line: line || 1, col: col || 1, message: singleLine(message) });
}

function carrierRuleName(bracket) {
  for (const name of ["NoStdlibOptionEither", "NoLegacyTry", "NoCatsEffect"]) {
    if (bracket.includes(name)) return name;
  }
  return bracket.split(".")[0];
}

function parseCarrierDiagnostics(output) {
  const found = [];
  const pattern = /^(.+\.scala):(\d+):(\d+): (error|warning): \[([^\]]+)\] (.*)$/gm;
  let match;
  while ((match = pattern.exec(output)) !== null) {
    found.push({ file: match[1], line: Number(match[2]), col: Number(match[3]), severity: match[4], rule: carrierRuleName(match[5]), message: match[6] });
  }
  return found;
}

function parseDiffDiagnostics(output, lang, rule, severity) {
  const found = [];
  const chunks = output.split(/^--- /m).slice(1);
  for (const chunk of chunks) {
    const header = chunk.split("\n")[0].trim();
    let file = header;
    if (file.startsWith("a/")) file = file.slice(1);
    if (path.isAbsolute(file)) {
      const relative = path.relative(repoRoot, file);
      if (!relative.startsWith("..")) file = relative;
    }
    const hunk = /^@@ -(\d+)/m.exec(chunk);
    found.push({ file: path.resolve(repoRoot, file), line: hunk ? Number(hunk[1]) : 1, col: 1, severity, rule, message: `${rule} would change this file` });
  }
  return found;
}

function compileStep(capture) {
  const result = runCaptured(process.execPath, ["scripts/root-bleep.mjs", "compile", ...ALL_COMPILE_PROJECTS]);
  capture.compileStatus = result.status;
  if (result.status !== 0) {
    toolFailures.push({ tool: "bleep", detail: `compile exited ${result.status}: ${singleLine(result.stderr || result.stdout)}` });
    return false;
  }
  return true;
}

function scalafixProject(csBin, scalafix, projects, project, files) {
  if (files.length === 0) return;
  const classpathParts = [...projectClosure(projects, project).flatMap(projectClasspathDirs), ...depJars(csBin, projects, project)];
  const groups = [
    { label: "carriers", config: path.join(repoRoot, ".scalafix.conf"), kind: "carriers" },
    { label: "RemoveUnused", config: path.join(repoRoot, "lint/remove-unused.conf"), kind: "rewrite", rule: "RemoveUnused" },
    { label: "OrganizeImports", config: path.join(repoRoot, "lint/organize-imports.conf"), kind: "rewrite", rule: "OrganizeImports" },
  ];
  for (const group of groups) {
    const cliArgs = [
      "--classpath", classpathParts.join(":"),
      "--tool-classpath", classesDir("lint-rules"),
      "--scalac-options", "-Wunused:all",
      "--sourceroot", repoRoot,
      "--scala-version", SCALAFIX_SCALA_VERSION,
      "--check",
      "--config", group.config,
      ...files,
    ];
    const [command, ...prefix] = scalafixArgs(scalafix, cliArgs);
    const result = runCaptured(command, [...prefix, ...[]]);
    const output = `${result.stdout}\n${result.stderr}`;
    if (group.kind === "carriers") {
      const found = parseCarrierDiagnostics(output);
      for (const item of found) addDiagnostic("scala", item.rule, item.severity, path.resolve(repoRoot, item.file), item.line, item.col, item.message);
      if (found.length === 0 && result.status !== 0) {
        toolFailures.push({ tool: "scalafix", detail: `${project} carriers exited ${result.status}: ${singleLine(output.replace(/WARNING[^\n]*/g, ""))}` });
      }
    } else {
      const found = parseDiffDiagnostics(output, "scala", group.rule, "warning");
      for (const item of found) addDiagnostic("scala", item.rule, item.severity, item.file, item.line, item.col, item.message);
      if (found.length === 0 && result.status !== 0) {
        toolFailures.push({ tool: "scalafix", detail: `${project} ${group.label} exited ${result.status}: ${singleLine(output.replace(/WARNING[^\n]*/g, ""))}` });
      }
    }
  }
}

function scalafmtRun(scalafmtResolved, mode, files) {
  if (files.length === 0) return;
  if (mode === "check") {
    // Per-file invocation: scalafmt 3.8.6 --check over many files loses diff
    // chunks nondeterministically under pipe capture (probed: 34-37 of 37-45
    // headers across runs). One file per run keeps the census deterministic.
    for (const file of files) {
      const full = scalafmtArgs(scalafmtResolved, ["--config", path.join(repoRoot, ".scalafmt.conf"), "--check", file]);
      const [command, ...args] = full;
      const result = runCaptured(command, args);
      const output = `${result.stdout}\n${result.stderr}`;
      const found = parseDiffDiagnostics(output, "scala", "scalafmt", "warning");
      for (const item of found) addDiagnostic("scala", item.rule, item.severity, item.file, item.line, item.col, item.message);
      if (found.length === 0 && result.status !== 0) {
        toolFailures.push({ tool: "scalafmt", detail: `check ${rel(file)} exited ${result.status}: ${singleLine(output.replace(/WARNING[^\n]*/g, ""))}` });
      }
    }
    return;
  }
  const full = scalafmtArgs(scalafmtResolved, ["--config", path.join(repoRoot, ".scalafmt.conf"), ...files]);
  const [command, ...args] = full;
  const result = runCaptured(command, args);
  const output = `${result.stdout}\n${result.stderr}`;
  if (result.status !== 0) {
    throw new Refusal(`lint fmt: scalafmt exited ${result.status}: ${singleLine(output.replace(/WARNING[^\n]*/g, ""))}`);
  }
}

function javaRun(files) {
  if (files.length === 0) return;
  const outDir = mkdtempSync(path.join(os.tmpdir(), "gates-lint-java-"));
  try {
    const result = runCaptured("javac", ["-Xlint:all", "-encoding", "UTF-8", "-d", outDir, ...files]);
    const output = `${result.stdout}\n${result.stderr}`;
    const pattern = /^(.+\.java):(\d+): (warning|error): (.*)$/gm;
    let match;
    let count = 0;
    while ((match = pattern.exec(output)) !== null) {
      count += 1;
      addDiagnostic("java", "javac-Xlint", match[3], path.resolve(repoRoot, match[1]), Number(match[2]), 1, match[4]);
    }
    if (count === 0 && result.status !== 0) {
      toolFailures.push({ tool: "javac", detail: `exited ${result.status}: ${singleLine(output)}` });
    }
  } finally {
    rmSync(outDir, { recursive: true, force: true });
  }
}

function jsRun(files) {
  for (const file of files) {
    const result = runCaptured(process.execPath, ["--check", file]);
    if (result.status !== 0) {
      const detail = singleLine(result.stderr || result.stdout).replace(`${repoRoot}/`, "");
      addDiagnostic("js", "node-check", "error", file, 1, 1, detail || "syntax check failed");
    }
  }
}

function depGraphRun(csBin, projects, capture) {
  const coords = [...new Set(LINT_PROJECTS.flatMap((project) => collectCoords(projects, project)))];
  const fetched = runCaptured(csBin, ["fetch", ...coords]);
  if (fetched.status !== 0) {
    toolFailures.push({ tool: "coursier", detail: `fetch for dependency graph exited ${fetched.status}: ${singleLine(fetched.stderr)}` });
    return;
  }
  const jars = fetched.stdout.split("\n").map((line) => line.trim()).filter(Boolean);
  capture.depJars = jars.length;
  capture.catsCoreJars = jars.filter((jar) => path.basename(jar).startsWith("cats-core")).length;
  for (const jar of jars) {
    const base = path.basename(jar);
    if (base.startsWith("cats-effect")) {
      diagnostics.push({ lang: "deps", rule: "dep:cats-effect", severity: "error", path: "bleep.definition.yaml", line: 1, col: 1, message: `resolved dependency present in graph: ${base.replace(/-\d.*\.jar$/, "")}` });
    }
  }
}

function gitChangedFiles(base) {
  const diff = runCaptured("git", ["diff", "--name-only", base]);
  const untracked = runCaptured("git", ["ls-files", "--others", "--exclude-standard"]);
  if (diff.status !== 0) throw new Refusal(`lint: git diff ${base} failed: ${singleLine(diff.stderr)}`);
  const names = [...diff.stdout.split("\n"), ...untracked.stdout.split("\n")].map((s) => s.trim()).filter(Boolean);
  return [...new Set(names)].map((name) => path.resolve(repoRoot, name));
}

function expandPaths(args) {
  const files = [];
  for (const arg of args) {
    const abs = path.resolve(repoRoot, arg);
    if (!existsSync(abs)) throw new Refusal(`lint: path not found: ${arg}`);
    if (statSync(abs).isDirectory()) {
      files.push(...walkFiles(abs, ".scala"), ...walkFiles(abs, ".java"), ...walkFiles(abs, ".mjs"));
    } else {
      files.push(abs);
    }
  }
  return [...new Set(files)].sort();
}

function selectFiles(mode, args, projects) {
  const byProject = ownedScalaFiles(projects);
  const allScala = [...byProject.values()].flat();
  let scalaByProject = byProject;
  let javaFiles = ownedJavaFiles();
  let jsFiles = ownedJsFiles();
  if (mode === "changed") {
    const baseAt = args.indexOf("--base");
    const base = baseAt >= 0 ? args[baseAt + 1] : null;
    if (!base) throw new Refusal("lint changed requires --base <git-ref>");
    const changed = new Set(gitChangedFiles(base));
    scalaByProject = new Map([...byProject.entries()].map(([project, files]) => [project, files.filter((f) => changed.has(f))]));
    javaFiles = javaFiles.filter((f) => changed.has(f));
    jsFiles = jsFiles.filter((f) => changed.has(f));
  } else if (mode === "paths") {
    const selected = new Set(expandPaths(args));
    if (selected.size === 0) throw new Refusal("lint: no files selected");
    for (const file of selected) {
      const owned = allScala.includes(file) || javaFiles.includes(file) || jsFiles.includes(file);
      if (!owned) throw new Refusal(`lint: path is outside owned lint scope: ${rel(file)}`);
    }
    scalaByProject = new Map([...byProject.entries()].map(([project, files]) => [project, files.filter((f) => selected.has(f))]));
    javaFiles = javaFiles.filter((f) => selected.has(f));
    jsFiles = jsFiles.filter((f) => selected.has(f));
  }
  return { scalaByProject, javaFiles, jsFiles };
}

function printReport(mode, capture, counts) {
  const lines = [];
  lines.push(`lint-report mode=${mode}`);
  lines.push(`tool bleep=${PINNED_BLEEP_VERSION} scalafix-cli=${SCALAFIX_CLI_VERSION} scalafmt=${SCALAFMT_VERSION} scalafix-via=${capture.scalafixKind} scalafmt-via=${capture.scalafmtKind}`);
  lines.push(`coverage scala-files=${counts.scala} java-files=${counts.java} js-files=${counts.js} dep-jars=${capture.depJars ?? 0} cats-core-jars=${capture.catsCoreJars ?? 0}`);
  for (const [pattern, reason] of EXCLUSIONS) lines.push(`exclusion ${pattern} :: ${reason}`);
  const sorted = [...diagnostics].sort((a, b) => `${a.path}:${a.line}:${a.col}:${a.rule}`.localeCompare(`${b.path}:${b.line}:${b.col}:${b.rule}`));
  for (const d of sorted) lines.push(`diagnostic lang=${d.lang} rule=${d.rule} severity=${d.severity} ${d.path}:${d.line}:${d.col} ${d.message}`);
  const groups = new Map();
  for (const d of diagnostics) {
    const key = `${d.lang} ${d.rule} ${d.severity}`;
    groups.set(key, (groups.get(key) ?? 0) + 1);
  }
  for (const key of [...groups.keys()].sort()) lines.push(`count ${key} n=${groups.get(key)}`);
  for (const failure of toolFailures) lines.push(`tool-failure tool=${failure.tool} ${failure.detail}`);
  const exitCode = toolFailures.length !== 0 ? 2 : diagnostics.length !== 0 ? 1 : 0;
  lines.push(`lint-exit ${exitCode} diagnostics=${diagnostics.length} tool-failures=${toolFailures.length}`);
  for (const line of lines) console.log(line);
  return exitCode;
}

function main(argv) {
  const [verb, ...rest] = argv;
  if (verb === "fmt") {
    const projects = parseDefinition();
    const csBin = resolveCoursier();
    const scalafmt = resolveScalafmt(csBin);
    const owned = ownedScalaFiles(projects);
    let files = [...owned.values()].flat();
    if (rest.length !== 0) {
      const selected = new Set(expandPaths(rest));
      files = files.filter((f) => selected.has(f));
    }
    scalafmtRun(scalafmt, "write", files);
    console.log(`fmt-complete scala-files=${files.length} (mutating; formatting only)`);
    return 0;
  }
  if (verb !== "lint") {
    throw new Refusal(`lint: unknown verb ${verb ?? "missing"} (lint|fmt)`);
  }
  let mode = "full";
  let modeArgs = rest;
  if (rest[0] === "changed") { mode = "changed"; modeArgs = rest.slice(1); }
  else if (rest.length !== 0 && rest[0] !== "full") { mode = "paths"; }
  else if (rest[0] === "full") { modeArgs = rest.slice(1); }
  const projects = parseDefinition();
  const csBin = resolveCoursier();
  const scalafix = resolveScalafix(csBin);
  const scalafmt = resolveScalafmt(csBin);
  const capture = { scalafixKind: scalafix.kind, scalafmtKind: scalafmt.kind, depJars: 0, catsCoreJars: 0 };
  const { scalaByProject, javaFiles, jsFiles } = selectFiles(mode, modeArgs, projects);
  const counts = { scala: [...scalaByProject.values()].reduce((n, f) => n + f.length, 0), java: javaFiles.length, js: jsFiles.length };
  const compiled = compileStep(capture);
  if (compiled) {
    for (const project of LINT_PROJECTS) scalafixProject(csBin, scalafix, projects, project, scalaByProject.get(project) ?? []);
    scalafmtRun(scalafmt, "check", [...scalaByProject.values()].flat());
  }
  javaRun(javaFiles);
  jsRun(jsFiles);
  depGraphRun(csBin, projects, capture);
  return printReport(mode, capture, counts);
}

try {
  process.exit(main(process.argv.slice(2)));
} catch (error) {
  console.error(error instanceof Refusal ? error.message : `lint: ${error.stack ?? error.message}`);
  process.exit(error instanceof Refusal ? 2 : 1);
}

