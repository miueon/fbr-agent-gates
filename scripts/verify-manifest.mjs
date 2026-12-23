#!/usr/bin/env node
// Verify the canonical release-manifest digest over a dist/ directory.
// Usage: node scripts/verify-manifest.mjs <dist-dir>
// The manifest digest covers the canonical field serialization exactly as
// scripts/root-bleep.mjs writes it: fields joined by "\n", no trailing newline,
// digest recorded as a trailing "digest=" line.
import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";
import path from "node:path";

const distDir = process.argv[2];
if (!distDir) {
  console.error("verify-manifest: usage: node scripts/verify-manifest.mjs <dist-dir>");
  process.exit(2);
}
const manifestPath = path.join(distDir, "release-manifest");
const text = readFileSync(manifestPath, "utf8");
const lines = text.replace(/\n$/, "").split("\n");
const digestLine = lines[lines.length - 1];
if (!digestLine.startsWith("digest=")) {
  console.error(`verify-manifest: last line of ${manifestPath} is not a digest line`);
  process.exit(1);
}
const recorded = digestLine.slice("digest=".length);
const canonical = lines.slice(0, -1).join("\n");
const computed = createHash("sha256").update(Buffer.from(canonical, "utf8")).digest("hex");
if (computed !== recorded) {
  console.error(`verify-manifest: digest mismatch: computed ${computed} != recorded ${recorded}`);
  process.exit(1);
}
console.log("release-manifest digest verified:", recorded);
