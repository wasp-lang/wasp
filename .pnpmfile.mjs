// Publishes the npm dependency versions of the apps that waspc's Generator
// produces as the `waspc-generator` pnpm catalog. The Generator owns the list
// (see `Wasp.Generator.DepVersions.Catalog`), so this file only projects it.
//
// pnpm loads this file before installing anything, so it can only use Node
// builtins.

import * as fs from "node:fs/promises";
import * as path from "node:path";

const WASPC_GENERATOR_CATALOG_URL = path.join(
  import.meta.dirname,
  "waspc/src/Wasp/Generator/DepVersions/catalog.json",
);

export const hooks = {
  async updateConfig(config) {
    config.catalogs ??= {};
    config.catalogs["waspc-generator"] = await readWaspcGeneratorCatalog();
    return config;
  },
};

// Each entry is `{ range, note? }`, and pnpm only needs the range.
async function readWaspcGeneratorCatalog() {
  const catalog = JSON.parse(
    await fs.readFile(WASPC_GENERATOR_CATALOG_URL, "utf8"),
  );
  return Object.fromEntries(
    Object.entries(catalog).map(([name, { range }]) => [name, range]),
  );
}
