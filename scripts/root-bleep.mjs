#!/usr/bin/env node
import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { gunzipSync } from "node:zlib";
import { cpSync, existsSync, mkdirSync, readFileSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const repoRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const PINNED_BLEEP_VERSION = "1.0.0-RC2";
const MAIN_CLASS = "fbrgates.cli.Main";

function gateVersion() {
  const versionPath = path.join(repoRoot, "VERSION");
  if (!existsSync(versionPath)) {
    throw new Refusal(`root-bleep: no VERSION file at ${versionPath}`);
  }
  const version = readFileSync(versionPath, "utf8").trim();
  if (!/^\d+\.\d+\.\d+$/.test(version)) {
    throw new Refusal(`root-bleep: VERSION '${version}' is not MAJOR.MINOR.PATCH`);
  }
  const gateVersionScala = readFileSync(
    path.join(repoRoot, "modules/cli/src/main/scala/fbrgates/cli/GateVersion.scala"),
    "utf8",
  );
  const match = /val version: String\s*= "([^"]+)"/.exec(gateVersionScala);
  const scalaVersion = match ? match[1] : "missing";
  if (scalaVersion !== version) {
    throw new Refusal(
      `root-bleep: VERSION pins ${version} but GateVersion.scala pins ${scalaVersion}; keep them equal`,
    );
  }
  return version;
}

function sha256HexOfFile(file) {
  return createHash("sha256").update(readFileSync(file)).digest("hex");
}

function sha256HexOfBytes(bytes) {
  return createHash("sha256").update(bytes).digest("hex");
}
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
      if (!output.includes(`PASSED ${suite}`) && !output.includes(`PASSED fbrgates.cli.${suite}`)) {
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

function stagePackageResources(releaseChecksumsText) {
  const staging = path.join(repoRoot, "modules/cli/target/package-staging");
  rmSync(staging, { recursive: true, force: true });
  mkdirSync(staging, { recursive: true });
  cpSync(path.join(repoRoot, "rules/sgconfig.yml"), path.join(staging, "sgconfig.yml"));
  cpSync(path.join(repoRoot, "rules/sg_rules"), path.join(staging, "sg_rules"), { recursive: true });
  cpSync(path.join(repoRoot, "rules/rule-ledger.csv"), path.join(staging, "rule-ledger.csv"));
  cpSync(path.join(repoRoot, "rules/test"), path.join(staging, "test"), { recursive: true });
  if (releaseChecksumsText !== undefined) {
    mkdirSync(path.join(staging, "native"), { recursive: true });
    writeFileSync(path.join(staging, "native/checksums.properties"), releaseChecksumsText);
    console.log("root-bleep: release staging writes native/checksums.properties without embedded binaries");
    return staging;
  }
  const platformKey = hostNativePlatformKey();
  const binaryName = platformKey.startsWith("windows-") ? "ast-grep.exe" : "ast-grep";
  const nativeBinary = path.join(repoRoot, "native", platformKey, binaryName);
  if (existsSync(nativeBinary)) {
    const destDir = path.join(staging, "native", platformKey);
    mkdirSync(destDir, { recursive: true });
    cpSync(nativeBinary, path.join(destDir, binaryName));
    const license = path.join(repoRoot, "native", platformKey, "LICENSE");
    if (existsSync(license)) cpSync(license, path.join(destDir, "LICENSE"));
    const sha = sha256HexOfFile(path.join(destDir, binaryName));
    writeFileSync(path.join(staging, "native/checksums.properties"), `${platformKey}=${sha}\n`);
    console.log(`root-bleep: embedded native asset ${platformKey} sha256=${sha}`);
  } else {
    console.log(
      `root-bleep: warning: no native asset for ${platformKey} at native/${platformKey}/${binaryName}; packaged jar will fail closed (exit 3) on shape/doctor until a release asset is acquired (issue 014)`,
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
  const outJar = path.join(repoRoot, "modules/cli/target", `fbr-gates-${gateVersion()}.jar`);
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

const NATIVE_PINNED = [
  {
    platform: "linux-x64-gnu",
    tarballUrl: "https://registry.npmjs.org/@ast-grep/cli-linux-x64-gnu/-/cli-linux-x64-gnu-0.45.3.tgz",
    tarballSha256: "53828b0acd21dde9f866be2c8513135bf90db9f0c2d931475b8029c534be4ce9",
    binaryEntry: "package/ast-grep",
    binaryName: "ast-grep",
    binarySha256: "7a5ab30160186184c0bf8bffc87da4af25123c183964cd98c11b0b354137db0a",
  },
  {
    platform: "linux-arm64-gnu",
    tarballUrl: "https://registry.npmjs.org/@ast-grep/cli-linux-arm64-gnu/-/cli-linux-arm64-gnu-0.45.3.tgz",
    tarballSha256: "cb2243c783debf759ac3c75390d64c3811b7d6b7e1b742aea0ce61d7c1b136ac",
    binaryEntry: "package/ast-grep",
    binaryName: "ast-grep",
    binarySha256: "0025bec1e0bc1e00de234b38e86177aa81d5971f1d44869b841d77cb936c2af9",
  },
  {
    platform: "darwin-x64",
    tarballUrl: "https://registry.npmjs.org/@ast-grep/cli-darwin-x64/-/cli-darwin-x64-0.45.3.tgz",
    tarballSha256: "75a69dc05c97174749cbb4ff8a79b8b30f4db6b52a5728784a3af3f8364b0559",
    binaryEntry: "package/ast-grep",
    binaryName: "ast-grep",
    binarySha256: "bb4464f0e13046dcd7f7b06177007a747bcee2cbe395c64a5b575f548fde053f",
  },
  {
    platform: "darwin-arm64",
    tarballUrl: "https://registry.npmjs.org/@ast-grep/cli-darwin-arm64/-/cli-darwin-arm64-0.45.3.tgz",
    tarballSha256: "3975513c7cce01bbdc68543c1618aa8b04a75b54fd0142d08805e906dca7cdc7",
    binaryEntry: "package/ast-grep",
    binaryName: "ast-grep",
    binarySha256: "5651f0c6dcbbf2f7813297f9eb8f6ba00fb4ee2d81410a8138ac6151416f31ad",
  },
  {
    platform: "windows-x64",
    tarballUrl: "https://registry.npmjs.org/@ast-grep/cli-win32-x64-msvc/-/cli-win32-x64-msvc-0.45.3.tgz",
    tarballSha256: "e11a5f9d6f831ae79d04d6a7430a43de53f903a1333a2d4e8a9fdd3d9df52c92",
    binaryEntry: "package/ast-grep.exe",
    binaryName: "ast-grep.exe",
    binarySha256: "daff0f5963faab7617045833132a3538c85eee65f3afeedf347f829a7b8d83fb",
  },
];

function readTarEntry(tarballBytes, entryName) {
  const tarBytes = gunzipSync(tarballBytes);
  let offset = 0;
  while (offset + 512 <= tarBytes.length) {
    const name = tarBytes.subarray(offset, offset + 100).toString("utf8").replace(/\0.*$/, "");
    if (name === "") break;
    const sizeText = tarBytes.subarray(offset + 124, offset + 136).toString("utf8").replace(/\0.*$/, "").trim();
    const size = sizeText === "" ? 0 : Number.parseInt(sizeText, 8);
    if (!Number.isFinite(size) || size < 0) {
      throw new Refusal(`root-bleep: malformed tar header in pinned tarball (${entryName})`);
    }
    const dataStart = offset + 512;
    if (name === entryName) {
      return Buffer.from(tarBytes.subarray(dataStart, dataStart + size));
    }
    offset = dataStart + Math.ceil(size / 512) * 512;
  }
  throw new Refusal(`root-bleep: pinned tarball has no entry ${entryName}`);
}

function acquireNativeForPlatform(pin, workDir) {
  const tarballName = `${pin.platform}.tgz`;
  const tarballPath = path.join(workDir, tarballName);
  let tarballBytes;
  if (existsSync(tarballPath) && sha256HexOfFile(tarballPath) === pin.tarballSha256) {
    tarballBytes = readFileSync(tarballPath);
    console.log(`root-bleep: cached ${pin.tarballUrl} sha256=${pin.tarballSha256}`);
  } else {
    const fetched = spawnCaptured("curl", ["-fsSL", "-o", tarballPath, pin.tarballUrl]);
    if (fetched.status !== 0) {
      if (fetched.stderr) process.stderr.write(fetched.stderr);
      throw new Refusal(`root-bleep: download failed for ${pin.platform} from ${pin.tarballUrl}`);
    }
    const actual = sha256HexOfFile(tarballPath);
    if (actual !== pin.tarballSha256) {
      throw new Refusal(
        `root-bleep: tarball sha256 mismatch for ${pin.platform}: expected ${pin.tarballSha256}, actual ${actual} (${pin.tarballUrl})`,
      );
    }
    tarballBytes = readFileSync(tarballPath);
  }
  const binaryBytes = readTarEntry(tarballBytes, pin.binaryEntry);
  const binarySha = sha256HexOfBytes(binaryBytes);
  if (binarySha !== pin.binarySha256) {
    throw new Refusal(
      `root-bleep: binary sha256 mismatch for ${pin.platform}: expected ${pin.binarySha256}, actual ${binarySha}`,
    );
  }
  return binaryBytes;
}

function collectFilesRecursively(dir) {
  const entries = [];
  for (const name of readdirSync(dir, { withFileTypes: true }).sort((a, b) => (a.name < b.name ? -1 : a.name > b.name ? 1 : 0))) {
    const full = path.join(dir, name.name);
    if (name.isDirectory()) entries.push(...collectFilesRecursively(full));
    else entries.push(full);
  }
  return entries;
}

function corpusHash() {
  const files = [
    path.join(repoRoot, "rules/sgconfig.yml"),
    ...collectFilesRecursively(path.join(repoRoot, "rules/sg_rules")),
  ];
  const entries = files.map((file) => ({
    relative: path.relative(repoRoot, file).replaceAll(path.sep, "/").replace(/^rules\//, ""),
    bytes: readFileSync(file),
  }));
  const digest = createHash("sha256");
  entries.sort((a, b) => (a.relative < b.relative ? -1 : a.relative > b.relative ? 1 : 0));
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

function canonicalManifestText(manifest) {
  const lines = [
    `gateVersion=${manifest.gateVersion}`,
    `mainJarSha256=${manifest.mainJarSha256}`,
    `corpusHash=${manifest.corpusHash}`,
  ];
  for (const platform of Object.keys(manifest.nativeSha256ByPlatform).sort()) {
    lines.push(`native:${platform}=${manifest.nativeSha256ByPlatform[platform]}`);
  }
  for (const name of Object.keys(manifest.embeddedEngineHashes).sort()) {
    lines.push(`engine:${name}=${manifest.embeddedEngineHashes[name]}`);
  }
  return lines.join("\n");
}

function releaseAssets() {
  const version = gateVersion();
  const licensePath = path.join(repoRoot, "native", "linux-x64-gnu", "LICENSE");
  if (!existsSync(licensePath)) {
    throw new Refusal(`root-bleep: pinned LICENSE missing at ${licensePath}; cannot stage native assets`);
  }
  const licenseBytes = readFileSync(licensePath);
  const licenseSha = sha256HexOfBytes(licenseBytes);
  if (licenseSha !== "81471889c77b2161a3e4dcdb1b2e6ca382e485766132d92d5fe1d7497e7dd2d9") {
    throw new Refusal(`root-bleep: pinned LICENSE sha256 drift: ${licenseSha}`);
  }
  const workDir = path.join(repoRoot, "native/.release-cache");
  mkdirSync(workDir, { recursive: true });
  const acquired = new Map();
  for (const pin of NATIVE_PINNED) {
    acquired.set(pin.platform, acquireNativeForPlatform(pin, workDir));
  }
  const nativeJarShaByPlatform = {};
  const nativeJars = [];
  for (const pin of NATIVE_PINNED) {
    const binaryBytes = acquired.get(pin.platform);
    const staging = path.join(repoRoot, "modules/cli/target/release-native-staging", pin.platform);
    rmSync(staging, { recursive: true, force: true });
    const nativeDir = path.join(staging, "native", pin.platform);
    mkdirSync(nativeDir, { recursive: true });
    writeFileSync(path.join(nativeDir, pin.binaryName), binaryBytes);
    writeFileSync(path.join(nativeDir, "LICENSE"), licenseBytes);
    writeFileSync(path.join(staging, "native", "checksums.properties"), `${pin.platform}=${pin.binarySha256}\n`);
    const nativeJarName = `fbr-gates-native-${version}-${pin.platform}.jar`;
    const nativeJarPath = path.join(repoRoot, "modules/cli/target", nativeJarName);
    mkdirSync(path.dirname(nativeJarPath), { recursive: true });
    const packStatus = spawn("java", ["scripts/DeterministicJar.java", nativeJarPath, MAIN_CLASS, staging]);
    if (packStatus !== 0) return packStatus;
    const sha = sha256HexOfFile(nativeJarPath);
    nativeJarShaByPlatform[pin.platform] = sha;
    nativeJars.push({ platform: pin.platform, fileName: nativeJarName, path: nativeJarPath, sha256: sha });
    console.log(`root-bleep: native asset ${pin.platform} jar sha256=${sha}`);
  }
  const embeddedEngineHashes = {};
  for (const pin of NATIVE_PINNED) embeddedEngineHashes[`ast-grep-${pin.platform}`] = pin.binarySha256;
  const checksumsLines = [];
  for (const pin of NATIVE_PINNED) {
    checksumsLines.push(`${pin.platform}=${pin.binarySha256}`);
    checksumsLines.push(`native-jar:${pin.platform}=${nativeJarShaByPlatform[pin.platform]}`);
  }
  const releaseChecksumsText = checksumsLines.join("\n") + "\n";
  const compileStatus = compileProjects(["engine", "rules", "cli"]);
  if (compileStatus !== 0) return compileStatus;
  const dirs = ["cli", "engine", "rules"].map(classesDir);
  for (const dir of dirs) {
    if (!existsSync(dir)) throw new Refusal(`root-bleep: compiled classes missing at ${dir}`);
  }
  const mainJarName = `fbr-gates-${version}.jar`;
  const outJar = path.join(repoRoot, "modules/cli/target", mainJarName);
  mkdirSync(path.dirname(outJar), { recursive: true });
  const stagingDir = stagePackageResources(releaseChecksumsText);
  const packStatus = spawn("java", ["scripts/DeterministicJar.java", outJar, MAIN_CLASS, ...dirs, stagingDir, ...depJars("cli")]);
  if (packStatus !== 0) return packStatus;
  const mainJarSha = sha256HexOfFile(outJar);
  console.log(`root-bleep: release main jar packaged sha256=${mainJarSha}`);
  const manifest = {
    gateVersion: version,
    mainJarSha256: mainJarSha,
    nativeSha256ByPlatform: nativeJarShaByPlatform,
    corpusHash: corpusHash(),
    embeddedEngineHashes,
  };
  const canonical = canonicalManifestText(manifest);
  const manifestDigest = sha256HexOfBytes(Buffer.from(canonical, "utf8"));
  const manifestText = `${canonical}\ndigest=${manifestDigest}\n`;
  const distDir = path.join(repoRoot, "dist");
  rmSync(distDir, { recursive: true, force: true });
  mkdirSync(distDir, { recursive: true });
  cpSync(outJar, path.join(distDir, mainJarName));
  for (const nativeJar of nativeJars) cpSync(nativeJar.path, path.join(distDir, nativeJar.fileName));
  cpSync(path.join(repoRoot, "NOTICE"), path.join(distDir, "NOTICE"));
  writeFileSync(path.join(distDir, "release-manifest"), manifestText);
  const assetNames = [mainJarName, ...nativeJars.map((jar) => jar.fileName), "release-manifest", "NOTICE"].sort();
  const sumsLines = assetNames.map((name) => `${sha256HexOfFile(path.join(distDir, name))}  ${name}`);
  writeFileSync(path.join(distDir, "SHA256SUMS"), sumsLines.join("\n") + "\n");
  console.log(`root-bleep: release assets written to dist/ (digest=${manifestDigest})`);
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
    case "release-assets":
      return releaseAssets();
    default:
      throw new Refusal(`root-bleep: unknown verb: ${verb ?? "missing"} (materialize|compile|test|package|release-assets)`);
  }
}

try {
  process.exit(main(process.argv.slice(2)));
} catch (error) {
  console.error(error instanceof Refusal ? error.message : `root-bleep: ${error.stack ?? error.message}`);
  process.exit(error instanceof Refusal ? 2 : 1);
}
