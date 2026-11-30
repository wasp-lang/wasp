// Publishes the npm dependency versions of the apps that waspc's Generator
// produces as the `waspc-generator` pnpm catalog. The Generator owns the list
// (see `Wasp.Generator.DepVersions.Catalog`), so this file only projects it.
//
// pnpm loads this file before installing anything, so it can only use Node
// builtins.

const { readFileSync } = require("node:fs");
const { join } = require("node:path");

const WASPC_GENERATOR_CATALOG_PATH = join(
  __dirname,
  "waspc/src/Wasp/Generator/DepVersions/catalog.json",
);

module.exports = {
  hooks: {
    updateConfig(config) {
      config.catalogs = {
        ...config.catalogs,
        "waspc-generator": readWaspcGeneratorCatalog(),
      };
      return config;
    },
  },
};

// Each entry is `{ range, note? }`, and pnpm only needs the range.
function readWaspcGeneratorCatalog() {
  const catalog = JSON.parse(
    readFileSync(WASPC_GENERATOR_CATALOG_PATH, "utf8"),
  );
  return Object.fromEntries(
    Object.entries(catalog).map(([name, { range }]) => [name, range]),
  );
}
