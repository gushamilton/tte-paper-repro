#!/usr/bin/env node

import fs from "node:fs/promises";
import path from "node:path";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";

const scriptDirectory = path.dirname(fileURLToPath(import.meta.url));
const repoRoot = path.resolve(scriptDirectory, "..");
const projectPackage = JSON.parse(await fs.readFile(path.join(repoRoot, "package.json"), "utf8"));
const expectedVersion = projectPackage.dependencies["@oai/artifact-tool"];
const nodeMajor = Number(process.versions.node.split(".")[0]);

if (nodeMajor < 22 || nodeMajor >= 26) {
  throw new Error(`Node ${process.versions.node} is outside the pinned supported range >=22 <26`);
}

const require = createRequire(import.meta.url);
const entryPath = require.resolve("@oai/artifact-tool");
const dependencyPackagePath = path.resolve(path.dirname(entryPath), "..", "package.json");
const dependencyPackage = JSON.parse(await fs.readFile(dependencyPackagePath, "utf8"));

if (dependencyPackage.version !== expectedVersion) {
  throw new Error(
    `@oai/artifact-tool ${dependencyPackage.version} resolved from ${entryPath}; expected ${expectedVersion}`,
  );
}

console.log(`Node runtime contract passed: node ${process.versions.node}; @oai/artifact-tool ${dependencyPackage.version}`);
