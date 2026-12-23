#!/usr/bin/env node
// Deterministic FBR bootstrap pin upgrade.
//
// Reads a release directory (local candidate copy or downloaded release base),
// verifies it against the canonical manifest digest, and rewrites the pin
// block in the target fbr-project lint.sh:
//   GATE_VERSION="<gateVersion>"
//   MANIFEST_DIGEST="<digest>"
//
// The upgrade is explicit (paths are arguments), reviewable (single git diff
// of two lines in the consumer repo), and reversible by reverting that commit.
// No latest-version resolution exists anywhere: the caller names the release.
//
// Usage:
//   node scripts/pin-upgrade.mjs --release <dir-or-url> --lint-sh <path-to-fbr-lint.sh> [--dry-run]
//
// Release resolution:
//   <dir>           local release copy (dist/ or an unpacked release download)
//   --release must point at a directory containing release-manifest + jars;
//   a URL is refused: downloading is the consumer bootstrap's job (lint.sh),
//   not the upgrade tool's, and CI/release publishing stays in the workflow.
import { createHash } from "node:crypto";
import { existsSync, readFileSync, writeFileSync } from "node:fs";
import path from "node:path";

function fail(message) {
  console.error(`pin-upgrade: ${message}`);
  process.exit(2);
}

function parseArgs(argv) {
  const options = { dryRun: false };
  let index = 0;
  while (index < argv.length) {
    const arg = argv[index];
    if (arg === "--release" || arg === "--lint-sh") {
      const value = argv[index + 1];
      if (value === undefined) fail(`${arg} requires a value`);
      options[arg === "--release" ? "release" : "lintSh"] = value;
      index += 2;
    } else if (arg === "--dry-run") {
      options.dryRun = true;
      index += 1;
    } else {
      fail(`unknown argument: ${arg}`);
    }
  }
  if (!options.release) fail("--release <dir> is required");
  if (!options.lintSh) fail("--lint-sh <path> is required");
  if (!/^https?:/i.test(options.release)) {
    // local directory path, validated below
  } else {
    fail("refusing a URL for --release: point --release at a verified local release copy (downloads belong to the consumer bootstrap)");
  }
  return options;
}

function manifestField(manifestLines, key) {
  const line = manifestLines.find((candidate) => candidate.startsWith(`${key}=`));
  return line === undefined ? undefined : line.slice(key.length + 1);
}

const options = parseArgs(process.argv.slice(2));
const releaseDir = path.resolve(options.release);
const manifestPath = path.join(releaseDir, "release-manifest");
if (!existsSync(manifestPath)) fail(`no release-manifest at ${manifestPath}; --release must be a release copy produced by 'just release-assets'`);
const manifestText = readFileSync(manifestPath, "utf8");
const lines = manifestText.replace(/\n$/, "").split("\n");
const digestLine = lines[lines.length - 1];
if (!digestLine.startsWith("digest=")) fail(`${manifestPath} has no trailing digest= line`);
const digest = digestLine.slice("digest=".length);
const canonical = lines.slice(0, -1).join("\n");
const computed = createHash("sha256").update(Buffer.from(canonical, "utf8")).digest("hex");
if (computed !== digest) fail(`release-manifest digest mismatch in ${manifestPath}: computed ${computed} != recorded ${digest}; refusing to upgrade the pin from unverified content`);
const gateVersion = manifestField(lines, "gateVersion");
const mainJarSha256 = manifestField(lines, "mainJarSha256");
if (!gateVersion || !mainJarSha256) fail(`${manifestPath} is missing gateVersion or mainJarSha256`);
const mainJar = path.join(releaseDir, `fbr-gates-${gateVersion}.jar`);
if (!existsSync(mainJar)) fail(`main jar missing at ${mainJar}`);
const actualMainJarSha = createHash("sha256").update(readFileSync(mainJar)).digest("hex");
if (actualMainJarSha !== mainJarSha256) fail(`main jar sha256 mismatch: manifest ${mainJarSha256}, actual ${actualMainJarSha}`);
for (const line of lines.slice(0, -1)) {
  const match = /^native:([\w-]+)=([0-9a-f]{64})$/.exec(line);
  if (!match) continue;
  const [, platform] = match;
  const nativeJar = path.join(releaseDir, `fbr-gates-native-${gateVersion}-${platform}.jar`);
  if (!existsSync(nativeJar)) fail(`native jar for ${platform} missing at ${nativeJar}`);
  const actual = createHash("sha256").update(readFileSync(nativeJar)).digest("hex");
  if (actual !== match[2]) fail(`native jar sha256 mismatch for ${platform}: manifest ${match[2]}, actual ${actual}`);
}

const lintShPath = path.resolve(options.lintSh);
if (!existsSync(lintShPath)) fail(`no lint.sh at ${lintShPath}`);
const lintSh = readFileSync(lintShPath, "utf8");
const versionPattern = /^GATE_VERSION="([^"]*)"$/m;
const digestPattern = /^MANIFEST_DIGEST="([^"]*)"$/m;
if (!versionPattern.test(lintSh)) fail(`${lintShPath} has no GATE_VERSION="..." pin line`);
if (!digestPattern.test(lintSh)) fail(`${lintShPath} has no MANIFEST_DIGEST="..." pin line`);
const currentVersion = versionPattern.exec(lintSh)[1];
const currentDigest = digestPattern.exec(lintSh)[1];
if (currentVersion === gateVersion && currentDigest === digest) {
  console.log(`pin-upgrade: ${lintShPath} already pins ${gateVersion} / ${digest.slice(0, 12)}...; nothing to do`);
  process.exit(0);
}
const updated = lintSh
  .replace(versionPattern, `GATE_VERSION="${gateVersion}"`)
  .replace(digestPattern, `MANIFEST_DIGEST="${digest}"`);
if (options.dryRun) {
  console.log(`pin-upgrade (dry run): would change ${lintShPath}:`);
  console.log(`  GATE_VERSION  ${currentVersion} -> ${gateVersion}`);
  console.log(`  MANIFEST_DIGEST ${currentDigest.slice(0, 12)}... -> ${digest.slice(0, 12)}...`);
  process.exit(0);
}
writeFileSync(lintShPath, updated);
console.log(`pin-upgrade: ${lintShPath} now pins gate ${gateVersion} with manifest digest ${digest}`);
console.log("pin-upgrade: review with git diff; revert the commit to roll back. Old cache entries remain and are reusable.");
