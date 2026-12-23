import { createPathsMatcher, parseTsconfig } from "get-tsconfig";
import * as path from "node:path";
import { prismaClientPackageName } from "./dependencyLinks.js";
import { getGeneratedAppDir, getSdkDir } from "./generatedAppDirs.js";

/**
 * Resolves imports through the `paths` of the project's tsconfig, the way
 * TypeScript does. Those are the `wasp/*` imports, which point at the
 * generated SDK, and the aliases that the project sets itself (e.g. `@/*`).
 * Neither is a package in `node_modules`, so a bundler can't find them on its
 * own.
 *
 * The Prisma client is a package, but the project's code can find another copy
 * of it than the SDK (see `linkWaspDependencies`). So it resolves the way it
 * does for the SDK, whose copy has the client generated for this project.
 */
export function importAliases(tsConfigFile: string): ImportAliasesPlugin {
  const projectDir = path.dirname(path.resolve(tsConfigFile));
  const sdkPackageJsonFile = path.join(
    getSdkDir(getGeneratedAppDir(projectDir)),
    "package.json",
  );
  let matchPaths: MatchPaths | undefined;

  return {
    name: "wasp:import-aliases",
    enforce: "pre",
    async resolveId(source, importer, options) {
      // A package's own imports are never the project's aliases.
      if (importer !== undefined && isInNodeModules(importer)) {
        return null;
      }
      if (source === prismaClientPackageName) {
        return this.resolve(source, sdkPackageJsonFile, {
          ...options,
          skipSelf: true,
        });
      }
      matchPaths ??= readPathsMatcher(tsConfigFile);
      for (const candidatePath of matchPaths(source)) {
        const resolvedId = await this.resolve(candidatePath, importer, {
          ...options,
          skipSelf: true,
        });
        if (resolvedId !== null) {
          return resolvedId;
        }
      }
      return null;
    },
    watchChange(changedFile) {
      // Vite gives the path with forward slashes on every OS.
      if (path.resolve(changedFile) === path.resolve(tsConfigFile)) {
        matchPaths = undefined;
      }
    },
  };
}

/**
 * The part of a plugin that Vite and Rollup share. Their own plugin types
 * don't fit each other.
 */
export interface ImportAliasesPlugin {
  name: string;
  enforce: "pre";
  resolveId(
    this: ResolveContext,
    source: string,
    importer: string | undefined,
    options: object,
  ): Promise<ResolvedImport | null>;
  watchChange(changedFile: string): void;
}

interface ResolveContext {
  resolve(
    source: string,
    importer: string | undefined,
    options: object,
  ): Promise<ResolvedImport | null>;
}

interface ResolvedImport {
  id: string;
}

type MatchPaths = (importSpecifier: string) => string[];

function readPathsMatcher(tsConfigFile: string): MatchPaths {
  const matchPaths = createPathsMatcher({
    path: tsConfigFile,
    config: parseTsconfig(tsConfigFile),
  });
  return matchPaths ?? (() => []);
}

function isInNodeModules(filePath: string): boolean {
  return /[\\/]node_modules[\\/]/.test(filePath);
}
