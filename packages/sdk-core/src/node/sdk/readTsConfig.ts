import {
  createPathsMatcher,
  parseTsconfig,
  type TsConfigJsonResolved,
} from "get-tsconfig";
import * as path from "node:path";

/**
 * Reads the tsconfig with everything it extends applied, the way TypeScript
 * sees it.
 *
 * The locations in `paths` and `outDir` are relative to the project dir,
 * whichever tsconfig they come from.
 */
export function readTsConfig(
  tsConfigFile: string,
  projectDir: string,
): TsConfigJsonResolved {
  const config = parseTsconfig(tsConfigFile);
  const { compilerOptions } = config;
  if (compilerOptions === undefined) {
    return config;
  }

  const { outDir, paths } = compilerOptions;
  // An alias matches itself, since `*` stands for any text.
  const matchPaths = createPathsMatcher({ path: tsConfigFile, config });
  const getAliasTargets = (alias: string) =>
    (matchPaths?.(alias) ?? []).map((target) =>
      path.relative(projectDir, target),
    );

  return {
    ...config,
    compilerOptions: {
      ...compilerOptions,
      ...(outDir !== undefined && {
        outDir: path.relative(
          projectDir,
          path.resolve(path.dirname(tsConfigFile), outDir),
        ),
      }),
      ...(paths !== undefined && {
        paths: Object.fromEntries(
          Object.keys(paths).map((alias) => [alias, getAliasTargets(alias)]),
        ),
      }),
    },
  };
}
