#!/usr/bin/env node
// Vendors a pinned subset of ethereum/tests TransactionTests.
//
// Usage: node scripts/vendor-transaction-tests.mjs
//
// The JSON files are committed so the test suite never needs the network. The
// huge 10 MiB data fixtures are excluded; the rest of the selected directories
// is small. Run this only when the pinned commit changes.

import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const commit = "c67e485ff8b5be9abc8ad15345ec21aa22e290d9";
const directories = [
  "ttAddress",
  "ttData",
  "ttEIP1559",
  "ttEIP2930",
  "ttGasLimit",
  "ttGasPrice",
  "ttNonce",
  "ttRSValue",
  "ttSignature",
  "ttVValue",
  "ttValue",
  "ttWrongRLP",
];

const root = path.dirname(path.dirname(fileURLToPath(import.meta.url)));
const target = path.join(
  root,
  "packages",
  "wei",
  "test",
  "fixtures",
  "transactiontests",
);

const api = `https://api.github.com/repos/ethereum/tests/contents`;

async function get(url, type) {
  const response = await fetch(url, {
    headers: { "User-Agent": "lantern-wei-fixture-vendor" },
  });
  if (!response.ok) {
    throw new Error(`${url}: ${response.status} ${response.statusText}`);
  }
  return type === "json" ? response.json() : response.text();
}

for (const directory of directories) {
  const listing = await get(
    `${api}/TransactionTests/${directory}?ref=${commit}`,
    "json",
  );
  const outputDirectory = path.join(target, directory);
  fs.mkdirSync(outputDirectory, { recursive: true });
  for (const entry of listing) {
    if (entry.type !== "file" || !entry.name.endsWith(".json")) continue;
    if (entry.size > 200_000) {
      console.log(`skip ${directory}/${entry.name} (${entry.size} bytes)`);
      continue;
    }
    const text = await get(
      `https://raw.githubusercontent.com/ethereum/tests/${commit}/TransactionTests/${directory}/${entry.name}`,
      "text",
    );
    fs.writeFileSync(path.join(outputDirectory, entry.name), text);
    console.log(`wrote ${directory}/${entry.name}`);
  }
}

const license = await get(
  `https://raw.githubusercontent.com/ethereum/tests/${commit}/LICENSE`,
  "text",
);
fs.writeFileSync(path.join(target, "LICENSE"), license);
console.log("wrote LICENSE");
