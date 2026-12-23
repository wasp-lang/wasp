import * as fs from "node:fs";
import * as path from "node:path";

/*
The generated code in `.wasp/out` imports packages like `express` or
`@wasp/sdk-core` by their names. Node, TypeScript and the bundlers find a
package by walking up the directory tree and looking into each `node_modules`
on the way.

That walk only reaches the project's `node_modules`, and what is in there
depends on the package manager. npm puts every installed package there. pnpm
only puts the packages the project lists itself, so the generated code would
not find the rest.

So Wasp links the packages into `.wasp/out/node_modules`, which is on that
walk under every package manager.
*/

type PackageJson = {
  name: string;
  version?: string;
  bin?: string | Record<string, string>;
  dependencies?: Record<string, string>;
  peerDependencies?: Record<string, string>;
  peerDependenciesMeta?: Record<string, { optional?: boolean }>;
};

const linksDirInGeneratedAppDir = "node_modules";

/**
 * `prisma generate` writes the client for the project's schema into `.prisma`
 * next to this package.
 */
export const prismaClientPackageName = "@prisma/client";

/** A link's path, and the path it points at. */
type Links = ReadonlyMap<string, string>;

/**
 * Links the packages that the generated code imports, and their executables,
 * into the `node_modules` of the generated app dir.
 *
 * The required peer dependencies of the Wasp package (e.g. `@wasp/server`)
 * each list the packages that one part of the app imports. We link those
 * packages from where each of them finds its own. That is the project's copy
 * when the project lists the package itself, so the generated code and the
 * project's code share it (e.g. React).
 *
 * The Prisma client is different when it's installed outside of the project,
 * like in a monorepo or in pnpm's global store. Other projects can use the same
 * installed package there, and each would overwrite the client that another one
 * generated. So the project gets its own copy of the package.
 */
export function linkWaspDependencies({
  waspPackageDir,
  projectDir,
  generatedAppDir,
}: {
  /** The real path of `@wasp/wasp`, next to which its dependencies are. */
  waspPackageDir: string;
  projectDir: string;
  generatedAppDir: string;
}): void {
  const linksDir = path.join(generatedAppDir, linksDirInGeneratedAppDir);

  const packageDirByName = new Map<string, string>();
  for (const appPartPackageName of getRequiredPeerDependencyNames(
    readPackageJson(waspPackageDir),
  )) {
    const appPartPackageDir = findRequiredPackageDir(
      appPartPackageName,
      waspPackageDir,
      linksDir,
    );
    packageDirByName.set(appPartPackageName, appPartPackageDir);

    const appPartPackageJson = readPackageJson(appPartPackageDir);
    for (const dependencyName of getRequiredDependencyNames(
      appPartPackageJson,
    )) {
      packageDirByName.set(
        dependencyName,
        findRequiredPackageDir(dependencyName, appPartPackageDir, linksDir),
      );
    }
    for (const dependencyName of getOptionalPeerDependencyNames(
      appPartPackageJson,
    )) {
      const dependencyDir = findPackageDir(
        dependencyName,
        appPartPackageDir,
        linksDir,
      );
      if (dependencyDir !== undefined) {
        packageDirByName.set(dependencyName, dependencyDir);
      }
    }
  }

  const links = new Map<string, string>();
  for (const [packageName, packageDir] of packageDirByName) {
    const linkPath = path.join(linksDir, packageName);
    if (
      packageName === prismaClientPackageName &&
      !isPathInside(packageDir, fs.realpathSync(projectDir))
    ) {
      copyPrismaClientPackageFiles(packageDir, linkPath);
      for (const dirName of listDirNames(packageDir)) {
        links.set(path.join(linkPath, dirName), path.join(packageDir, dirName));
      }
    } else {
      links.set(linkPath, packageDir);
    }
    for (const [binName, binFile] of getBinFiles(packageDir)) {
      links.set(path.join(linksDir, ".bin", binName), binFile);
    }
  }

  syncLinks(linksDir, links);
}

/**
 * Whether the import is of a package that Wasp linked into the generated app
 * dir, e.g. `zod/v4`.
 */
export function isWaspDependencyImport(
  generatedAppDir: string,
  importSpecifier: string,
): boolean {
  const packageName = getImportedPackageName(importSpecifier);
  return (
    packageName !== undefined &&
    fs.existsSync(
      path.join(generatedAppDir, linksDirInGeneratedAppDir, packageName),
    )
  );
}

/**
 * The name of the package that the import is of, e.g. `@wasp/auth` for
 * `@wasp/auth/browser`. `undefined` when it imports a file by its path, or
 * names only a scope.
 */
export function getImportedPackageName(
  importSpecifier: string,
): string | undefined {
  if (importSpecifier.startsWith(".") || path.isAbsolute(importSpecifier)) {
    return undefined;
  }
  const [scopeOrName, nameInScope] = importSpecifier.split("/");
  if (!importSpecifier.startsWith("@")) {
    return scopeOrName;
  }
  return nameInScope === undefined
    ? undefined
    : `${scopeOrName}/${nameInScope}`;
}

function getRequiredDependencyNames(packageJson: PackageJson): string[] {
  return [
    ...Object.keys(packageJson.dependencies ?? {}),
    ...getRequiredPeerDependencyNames(packageJson),
  ];
}

function getRequiredPeerDependencyNames(packageJson: PackageJson): string[] {
  return Object.keys(packageJson.peerDependencies ?? {}).filter(
    (name) => !isOptionalPeerDependency(packageJson, name),
  );
}

function getOptionalPeerDependencyNames(packageJson: PackageJson): string[] {
  return Object.keys(packageJson.peerDependencies ?? {}).filter((name) =>
    isOptionalPeerDependency(packageJson, name),
  );
}

function isOptionalPeerDependency(
  packageJson: PackageJson,
  name: string,
): boolean {
  return packageJson.peerDependenciesMeta?.[name]?.optional === true;
}

function findRequiredPackageDir(
  packageName: string,
  fromDir: string,
  linksDir: string,
): string {
  const packageDir = findPackageDir(packageName, fromDir, linksDir);
  if (packageDir === undefined) {
    throw new Error(
      `Couldn't find ${packageName}, which comes with @wasp/wasp. Install your project's dependencies again.`,
    );
  }
  return packageDir;
}

/**
 * Finds the package like Node does from `fromDir`, but through the file
 * system, because a package's `exports` can hide its `package.json` from
 * `require.resolve`.
 */
function findPackageDir(
  packageName: string,
  fromDir: string,
  linksDir: string,
): string | undefined {
  for (const dir of getDirAndItsAncestors(fromDir)) {
    const candidateDir = path.join(dir, "node_modules", packageName);
    // A link must not point at itself, or a stale link would never go away.
    const isOurLink = isPathInside(candidateDir, linksDir);
    if (!isOurLink && fs.existsSync(path.join(candidateDir, "package.json"))) {
      return fs.realpathSync(candidateDir);
    }
  }
  return undefined;
}

function getDirAndItsAncestors(dir: string): string[] {
  const parentDir = path.dirname(dir);
  return parentDir === dir ? [dir] : [dir, ...getDirAndItsAncestors(parentDir)];
}

function isPathInside(filePath: string, dir: string): boolean {
  return filePath.startsWith(dir + path.sep);
}

/** The package's executables: their names and files. */
function getBinFiles(packageDir: string): [string, string][] {
  const { name, bin } = readPackageJson(packageDir);
  if (bin === undefined) {
    return [];
  }
  // A lone file is an executable named like the package, without its scope.
  const binFileByName =
    typeof bin === "string" ? { [path.posix.basename(name)]: bin } : bin;
  return Object.entries(binFileByName).map(([binName, binFile]) => [
    binName,
    path.join(packageDir, binFile),
  ]);
}

/**
 * The package's own files import the generated client, and Node looks for it
 * from where a file really is, so they can't be links. The folders in the
 * package don't import it. They are also most of its size, so they stay links.
 */
function copyPrismaClientPackageFiles(
  packageDir: string,
  copyDir: string,
): void {
  if (fs.lstatSync(copyDir, { throwIfNoEntry: false })?.isSymbolicLink()) {
    fs.rmSync(copyDir);
  }
  const isCopyUpToDate =
    fs.existsSync(path.join(copyDir, "package.json")) &&
    readPackageJson(copyDir).version === readPackageJson(packageDir).version;
  if (isCopyUpToDate) {
    return;
  }

  fs.rmSync(copyDir, { recursive: true, force: true });
  // The client that another version generated.
  fs.rmSync(path.join(copyDir, "../../.prisma"), {
    recursive: true,
    force: true,
  });
  fs.mkdirSync(copyDir, { recursive: true });
  for (const entry of fs.readdirSync(packageDir, { withFileTypes: true })) {
    if (entry.isFile()) {
      fs.copyFileSync(
        path.join(packageDir, entry.name),
        path.join(copyDir, entry.name),
      );
    }
  }
}

function listDirNames(dir: string): string[] {
  return fs
    .readdirSync(dir, { withFileTypes: true })
    .filter((entry) => entry.isDirectory())
    .map((entry) => entry.name);
}

/**
 * Only touches the links that changed. Vite and the server resolve packages
 * through them while Wasp recompiles the app.
 */
function syncLinks(linksDir: string, links: Links): void {
  for (const [linkPath, targetPath] of links) {
    // Relative links survive moving the project.
    const relativeTargetPath = path.relative(
      path.dirname(linkPath),
      targetPath,
    );
    if (readLinkIfExists(linkPath) === relativeTargetPath) {
      continue;
    }
    fs.mkdirSync(path.dirname(linkPath), { recursive: true });
    fs.rmSync(linkPath, { recursive: true, force: true });
    fs.symlinkSync(relativeTargetPath, linkPath);
  }

  for (const existingLinkPath of listLinks(linksDir)) {
    if (!links.has(existingLinkPath)) {
      fs.rmSync(existingLinkPath, { force: true });
    }
  }
}

/**
 * The links are in `linksDir` itself, in scope dirs like `@wasp`, in `.bin`, and
 * in the project's own copy of the Prisma client package.
 */
function listLinks(dir: string): string[] {
  if (!fs.existsSync(dir)) {
    return [];
  }
  return fs.readdirSync(dir, { withFileTypes: true }).flatMap((entry) => {
    const entryPath = path.join(dir, entry.name);
    if (entry.isSymbolicLink()) {
      return [entryPath];
    }
    return entry.isDirectory() ? listLinks(entryPath) : [];
  });
}

function readLinkIfExists(linkPath: string): string | undefined {
  try {
    return fs.readlinkSync(linkPath);
  } catch {
    return undefined;
  }
}

function readPackageJson(packageDir: string): PackageJson {
  return JSON.parse(
    fs.readFileSync(path.join(packageDir, "package.json"), "utf-8"),
  );
}
