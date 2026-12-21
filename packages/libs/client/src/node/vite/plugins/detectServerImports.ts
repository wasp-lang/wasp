import path from "path";
import type { Plugin } from "vite";
import { NITRO_ENVIRONMENT_NAME } from "./environments.js";

export function detectServerImports(srcDir: string): Plugin {
  let parsePathToUserCode!: ParsePathToUserCodeFn;
  return {
    name: "wasp:detect-server-imports",
    enforce: "pre",
    applyToEnvironment: (environment) =>
      environment.name !== NITRO_ENVIRONMENT_NAME,
    configResolved(config) {
      parsePathToUserCode = createPathToUserCodeParser(config.root, srcDir);
    },
    resolveId(source, importer) {
      if (!importer) {
        return;
      }

      const pathToUserCode = parsePathToUserCode(importer);
      if (!pathToUserCode) {
        return;
      }

      if (isServerImport(source)) {
        throw new Error(
          `Server code cannot be imported in the client code. Import from "${source}" in "${pathToUserCode}" is not allowed.`,
        );
      }
    },
  };
}

function isServerImport(moduleName: string): boolean {
  return moduleName.startsWith("wasp/server");
}

type RelativePathToUserCode = string & { _brand: "relativePathToUserCode" };

type ParsePathToUserCodeFn = (
  importerPath: string,
) => RelativePathToUserCode | null;

function createPathToUserCodeParser(
  waspProjectDirPath: string,
  srcDir: string,
): ParsePathToUserCodeFn {
  return (importerPath: string): RelativePathToUserCode | null => {
    const importerPathRelativeToWaspProjectDir = path.relative(
      waspProjectDirPath,
      importerPath,
    );
    return importerPathRelativeToWaspProjectDir.startsWith(srcDir)
      ? (importerPathRelativeToWaspProjectDir as RelativePathToUserCode)
      : null;
  };
}
