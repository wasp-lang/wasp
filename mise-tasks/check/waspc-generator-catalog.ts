#!/usr/bin/env node
//MISE description="Checks that the Generator's dependency catalog (catalog:waspc-generator) is used only as intended."
/// <reference types="node" />

// The Generator owns the npm dependency versions of the apps it produces (see
// `Wasp.Generator.DepVersions.Catalog`). This checks that:
// - Only the packages that are part of the Generator's output use them.
// - Those packages don't bypass them.
// - The Generator reads every one of them.

import { execaSync } from "execa";
import { readdirSync, readFileSync } from "node:fs";
import { join, relative } from "node:path";
import { getRepoRootPath, getWaspcDirPath } from "../../waspc/tools/utils.ts";

const CATALOG_SPECIFIER = "catalog:waspc-generator";
const CATALOG_PATH = join(
  getWaspcDirPath(),
  "src/Wasp/Generator/DepVersions/catalog.json",
);
const ALLOWED_CONSUMER_DIRS = [/^packages\/libs\/[^/]+$/, /^packages\/spec$/];
const DEPENDENCY_FIELDS = [
  "dependencies",
  "peerDependencies",
  "devDependencies",
  "optionalDependencies",
] as const;
// Matches `catalogVersionRange "react"` and captures `react`. Lookups must
// use a string literal for this to find them.
const HASKELL_CATALOG_LOOKUP = /catalogVersionRange "([^"]*)"/g;

type WorkspacePackage = {
  dir: string;
  packageJson: Partial<
    Record<(typeof DEPENDENCY_FIELDS)[number], Record<string, string>>
  >;
};

checkGeneratorCatalog();

function checkGeneratorCatalog(): void {
  const catalogPackageNames = Object.keys(
    JSON.parse(readFileSync(CATALOG_PATH, "utf-8")),
  );
  const workspacePackages = getWorkspacePackages();

  const errors = [
    ...checkOnlyAllowedPackagesUseCatalog(workspacePackages),
    ...checkAllowedPackagesDontBypassCatalog(
      workspacePackages,
      catalogPackageNames,
    ),
    ...checkGeneratorReadsEveryEntry(catalogPackageNames),
  ];

  if (errors.length > 0) {
    for (const error of errors) {
      console.error(`ERROR: ${error}\n`);
    }
    process.exitCode = 1;
  } else {
    console.log(`${CATALOG_SPECIFIER} is used correctly.`);
  }
}

function checkOnlyAllowedPackagesUseCatalog(
  workspacePackages: WorkspacePackage[],
): string[] {
  return workspacePackages
    .filter((pkg) => !isAllowedConsumer(pkg))
    .flatMap((pkg) =>
      getDependencies(pkg)
        .filter(({ specifier }) => specifier === CATALOG_SPECIFIER)
        .map(
          ({ field, name }) =>
            `${pkgJsonPath(pkg)}: ${field}.${name} uses "${CATALOG_SPECIFIER}", ` +
            `but only packages/libs/* and packages/spec may use it, since they are part of the Generator's output. ` +
            `Declare the version in this package (or use the default "catalog:") instead.`,
        ),
    );
}

function checkAllowedPackagesDontBypassCatalog(
  workspacePackages: WorkspacePackage[],
  catalogPackageNames: string[],
): string[] {
  return workspacePackages.filter(isAllowedConsumer).flatMap((pkg) =>
    getDependencies(pkg)
      .filter(
        ({ name, specifier }) =>
          catalogPackageNames.includes(name) && specifier !== CATALOG_SPECIFIER,
      )
      .map(
        ({ field, name, specifier }) =>
          `${pkgJsonPath(pkg)}: ${field}.${name} is "${specifier}", ` +
          `but ${name} is in the Generator's dependency catalog. ` +
          `Use "${CATALOG_SPECIFIER}" so it matches the version the Generator uses.`,
      ),
  );
}

function checkGeneratorReadsEveryEntry(
  catalogPackageNames: string[],
): string[] {
  const readPackageNames = new Set(
    findHaskellFiles(join(getWaspcDirPath(), "src")).flatMap(
      readCatalogLookups,
    ),
  );
  return catalogPackageNames
    .filter((name) => !readPackageNames.has(name))
    .map(
      (name) =>
        `${relative(getRepoRootPath(), CATALOG_PATH)}: ${name} is never read by the Generator ` +
        `(no $$(catalogVersionRange "${name}") in waspc/src). ` +
        `Read it where the Generator adds ${name} to the generated app, or remove it from the catalog.`,
    );
}

function getWorkspacePackages(): WorkspacePackage[] {
  const { stdout } = execaSync(
    "pnpm",
    ["ls", "--recursive", "--depth=-1", "--json"],
    { cwd: getRepoRootPath() },
  );
  const packages: { path: string }[] = JSON.parse(stdout);
  return packages.map(({ path }) => ({
    dir: relative(getRepoRootPath(), path),
    packageJson: JSON.parse(readFileSync(join(path, "package.json"), "utf-8")),
  }));
}

function isAllowedConsumer(pkg: WorkspacePackage): boolean {
  return ALLOWED_CONSUMER_DIRS.some((dirRegex) => dirRegex.test(pkg.dir));
}

function getDependencies(
  pkg: WorkspacePackage,
): { field: string; name: string; specifier: string }[] {
  return DEPENDENCY_FIELDS.flatMap((field) =>
    Object.entries(pkg.packageJson[field] ?? {}).map(([name, specifier]) => ({
      field,
      name,
      specifier,
    })),
  );
}

function pkgJsonPath(pkg: WorkspacePackage): string {
  return join(pkg.dir, "package.json");
}

function findHaskellFiles(dir: string): string[] {
  return readdirSync(dir, { recursive: true, encoding: "utf-8" })
    .filter((file) => file.endsWith(".hs"))
    .map((file) => join(dir, file));
}

// Skips `--` comment lines, so that examples in docs don't count as reads.
function readCatalogLookups(haskellFile: string): string[] {
  return readFileSync(haskellFile, "utf-8")
    .split("\n")
    .filter((line) => !line.trimStart().startsWith("--"))
    .flatMap((line) =>
      Array.from(line.matchAll(HASKELL_CATALOG_LOOKUP), (match) => match[1]!),
    );
}
