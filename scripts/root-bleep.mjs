#!/usr/bin/env node
import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { cpSync, existsSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const repoRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const PINNED_BLEEP_VERSION = "1.0.0-RC2";
const GATE_VERSION = "0.1.0";
const MAIN_CLASS = "fbrgates.cli.Main";
const bleepBin = process.env.BLEEP_BIN ?? path.join(process.env.HOME ?? "", ".local/bin/bleep");

class Refusal extends Error {
  constructor(message) {
    super(message);
    this.code = 2;
  }
}

function spawn(command, args) {
  const result = spawnSync(command, args, {
    cwd: repoRoot,
    encoding: "utf8",
    env: { ...process.env },
    maxBuffer: 512 * 1024 * 1024,
  });
  if (result.stdout) process.stdout.write(result.stdout);
  if (result.stderr) process.stderr.write(result.stderr);
  if (result.error) throw new Refusal(`root-bleep: failed to run ${command}: ${result.error.message}`);
  return result.status ?? 1;
}

function spawnCaptured(command, args) {
  const result = spawnSync(command, args, {
    cwd: repoRoot,
    encoding: "utf8",
    env: { ...process.env },
    maxBuffer: 512 * 1024 * 1024,
  });
  if (result.error) throw new Refusal(`root-bleep: failed to run ${command}: ${result.error.message}`);
  return result;
}

function materialize() {
  const definitionPath = path.join(repoRoot, "bleep.definition.yaml");
  if (!existsSync(definitionPath)) {
    throw new Refusal(`root-bleep: no bleep.definition.yaml at ${definitionPath}`);
  }
  const definition = readFileSync(definitionPath, "utf8");
  const match = /^\$version:\s*(\S+)\s*$/m.exec(definition);
  const pinned = match ? match[1] : "missing";
  if (pinned !== PINNED_BLEEP_VERSION) {
    throw new Refusal(
      `root-bleep: bleep.definition.yaml pins bleep ${pinned}, expected ${PINNED_BLEEP_VERSION}`,
    );
  }
  if (!existsSync(bleepBin)) {
    throw new Refusal(
      `root-bleep: bleep binary not found at ${bleepBin}; set BLEEP_BIN or install pinned bleep ${PINNED_BLEEP_VERSION} at ~/.local/bin/bleep`,
    );
  }
  writeFileSync(path.join(repoRoot, "bleep.yaml"), definition);
  console.log(`root-bleep: materialized bleep.yaml (pinned bleep ${PINNED_BLEEP_VERSION})`);
  return 0;
}

function definitionBlock(definition, projectId) {
  const pattern = new RegExp(
    `^  ${projectId.replace(/[.*+?^${}()|[\]\\]/g, "\\$&")}:\\n((?:[^\\n]*\\n)*?)(?=^  [\\w-]+:|$(?![\\s\\S]))`,
    "m",
  );
  const match = pattern.exec(definition);
  if (!match) throw new Refusal(`root-bleep: project ${projectId} not found in bleep.definition.yaml`);
  return match[1];
}

function projectDependencies(definition, projectId) {
  const block = definitionBlock(definition, projectId);
  const depsMatch = /dependencies: \[([^\]]*)\]/.exec(block);
  const dependsMatch = /dependsOn: \[([^\]]*)\]/.exec(block);
  return {
    libraryDeps: depsMatch ? depsMatch[1].split(",").map((c) => c.trim()).filter(Boolean) : [],
    projectDeps: dependsMatch ? dependsMatch[1].split(",").map((c) => c.trim()).filter(Boolean) : [],
  };
}

function collectCoords(fromProject) {
  const definition = readFileSync(path.join(repoRoot, "bleep.definition.yaml"), "utf8");
  const coords = [];
  const queue = [fromProject];
  const seen = new Set();
  while (queue.length !== 0) {
    const current = queue.shift();
    if (seen.has(current)) continue;
    seen.add(current);
    const { libraryDeps, projectDeps } = projectDependencies(definition, current);
    for (const dep of libraryDeps) {
      const scoped = /^([\w.-]+)::([\w.-]+):([\w.+\-]+)$/.exec(dep);
      coords.push(scoped ? `${scoped[1]}:${scoped[2]}_3:${scoped[3]}` : dep);
    }
    queue.push(...projectDeps);
  }
  return [...new Set(coords)];
}

function depJars(fromProject) {
  const coords = collectCoords(fromProject);
  if (coords.length === 0) return [];
  const coursierBin = existsSync(path.join(process.env.HOME ?? "", ".local/share/coursier/bin/cs"))
    ? path.join(process.env.HOME ?? "", ".local/share/coursier/bin/cs")
    : "cs";
  const fetched = spawnCaptured(coursierBin, ["fetch", ...coords]);
  if (fetched.status !== 0) {
    if (fetched.stdout) process.stdout.write(fetched.stdout);
    if (fetched.stderr) process.stderr.write(fetched.stderr);
    throw new Refusal(`root-bleep: coursier fetch failed for ${fromProject} dependencies`);
  }
  return (fetched.stdout ?? "").split("\n").map((line) => line.trim()).filter(Boolean);
}

function classesDir(projectId) {
  return path.join(repoRoot, ".bleep/projects", projectId, "builds/normal/classes");
}

function compileProjects(projects) {
  materialize();
  return spawn(bleepBin, ["compile", ...projects]);
}

function testProject(project, suites) {
  materialize();
  const testName = project.endsWith("-test") ? project : `${project}-test`;
  const args = ["test", testName];
  for (const suite of suites) args.push("--only", suite);
  const result = spawnCaptured(bleepBin, args);
  if (result.stdout) process.stdout.write(result.stdout);
  if (result.stderr) process.stderr.write(result.stderr);
  if (result.status !== 0) return result.status ?? 1;
  const rawOutput = `${result.stdout ?? ""}\n${result.stderr ?? ""}`;
  const output = rawOutput.replace(/\u001b\[[0-9;]*m/g, "");
  if (suites.length !== 0) {
    for (const suite of suites) {
      if (!output.includes(`PASSED ${suite}`)) {
        console.error(`root-bleep: requested suite ${suite} produced no PASSED receipt; refusing zero-test success`);
        return 2;
      }
    }
  } else if (!output.includes("PASSED")) {
    console.error("root-bleep: test run produced no PASSED receipt; refusing zero-test success");
    return 2;
  }
  return 0;
}

function hostNativePlatformKey() {
  const os =
    process.platform === "linux"
      ? "linux"
      : process.platform === "darwin"
        ? "darwin"
        : process.platform === "win32"
          ? "windows"
          : process.platform;
  const arch = process.arch === "x64" ? "x64" : process.arch === "arm64" ? "arm64" : process.arch;
  const libc = os === "linux" ? "-gnu" : "";
  return `${os}-${arch}${libc}`;
}

function stagePackageResources() {
  const staging = path.join(repoRoot, "modules/cli/target/package-staging");
  rmSync(staging, { recursive: true, force: true });
  mkdirSync(staging, { recursive: true });
  cpSync(path.join(repoRoot, "rules/sgconfig.yml"), path.join(staging, "sgconfig.yml"));
  cpSync(path.join(repoRoot, "rules/sg_rules"), path.join(staging, "sg_rules"), { recursive: true });
  cpSync(path.join(repoRoot, "rules/rule-ledger.csv"), path.join(staging, "rule-ledger.csv"));
  cpSync(path.join(repoRoot, "rules/test"), path.join(staging, "test"), { recursive: true });
  const platformKey = hostNativePlatformKey();
  const nativeBinary = path.join(repoRoot, "native", platformKey, "ast-grep");
  if (existsSync(nativeBinary)) {
    const destDir = path.join(staging, "native", platformKey);
    mkdirSync(destDir, { recursive: true });
    cpSync(nativeBinary, path.join(destDir, "ast-grep"));
    const license = path.join(repoRoot, "native", platformKey, "LICENSE");
    if (existsSync(license)) cpSync(license, path.join(destDir, "LICENSE"));
    const sha = createHash("sha256")
      .update(readFileSync(path.join(destDir, "ast-grep")))
      .digest("hex");
    writeFileSync(path.join(staging, "native/checksums.properties"), `${platformKey}=${sha}\n`);
    console.log(`root-bleep: embedded native asset ${platformKey} sha256=${sha}`);
  } else {
    console.log(
      `root-bleep: warning: no native asset for ${platformKey} at native/${platformKey}/ast-grep; packaged jar will fail closed (exit 3) on shape/doctor until a release asset is acquired (issue 014)`,
    );
  }
  return staging;
}

function packageJar() {
  const compileStatus = compileProjects(["engine", "rules", "cli"]);
  if (compileStatus !== 0) return compileStatus;
  const dirs = ["cli", "engine", "rules"].map(classesDir);
  for (const dir of dirs) {
    if (!existsSync(dir)) throw new Refusal(`root-bleep: compiled classes missing at ${dir}`);
  }
  const jars = depJars("cli");
  const outJar = path.join(repoRoot, "modules/cli/target", `fbr-gates-${GATE_VERSION}.jar`);
  mkdirSync(path.dirname(outJar), { recursive: true });
  const stagingDir = stagePackageResources();
  const packStatus = spawn("java", [
    "scripts/DeterministicJar.java",
    outJar,
    MAIN_CLASS,
    ...dirs,
    stagingDir,
    ...jars,
  ]);
  if (packStatus !== 0) return packStatus;
  const sha256 = createHash("sha256").update(readFileSync(outJar)).digest("hex");
  console.log(`root-bleep: packaged ${path.relative(repoRoot, outJar)} sha256=${sha256}`);
  return 0;
}

function parseArgs(argv) {
  const [verb, ...rest] = argv;
  const options = { suites: [] };
  const positionals = [];
  let index = 0;
  while (index !== rest.length) {
    const arg = rest[index];
    if (arg === "--only") {
      const next = rest[index + 1];
      if (next === undefined) throw new Refusal("root-bleep: --only requires a suite name");
      options.suites.push(next);
      index += 2;
    } else if (arg.startsWith("--")) {
      throw new Refusal(`root-bleep: unknown option: ${arg}`);
    } else {
      positionals.push(arg);
      index += 1;
    }
  }
  return { verb, options, positionals };
}

function main(argv) {
  const { verb, options, positionals } = parseArgs(argv);
  switch (verb) {
    case "materialize":
      return materialize();
    case "compile": {
      if (positionals.length === 0) throw new Refusal("root-bleep: compile requires at least one project");
      return compileProjects(positionals);
    }
    case "test": {
      const [project] = positionals;
      if (!project) throw new Refusal("root-bleep: test requires a project");
      return testProject(project, options.suites);
    }
    case "package":
      return packageJar();
    default:
      throw new Refusal(`root-bleep: unknown verb: ${verb ?? "missing"} (materialize|compile|test|package)`);
  }
}

try {
  process.exit(main(process.argv.slice(2)));
} catch (error) {
  console.error(error instanceof Refusal ? error.message : `root-bleep: ${error.stack ?? error.message}`);
  process.exit(error instanceof Refusal ? 2 : 1);
}
