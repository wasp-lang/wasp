// Publishes the npm dependency versions of the apps that waspc's Generator
// produces as the `generator` pnpm catalog. The Generator owns the list (see
// `Wasp.Generator.DepVersions.Catalog`), so this file only projects it.
//
// pnpm loads this file before installing anything, so it can only use Node
// builtins.

const { readFileSync } = require("node:fs");
const { join } = require("node:path");

const GENERATOR_CATALOG_PATH = join(
  __dirname,
  "waspc/src/Wasp/Generator/DepVersions/catalog.json",
);

module.exports = {
  hooks: {
    updateConfig(config) {
      config.catalogs = {
        ...config.catalogs,
        generator: JSON.parse(readFileSync(GENERATOR_CATALOG_PATH, "utf8")),
      };
      return config;
    },
  },
};
