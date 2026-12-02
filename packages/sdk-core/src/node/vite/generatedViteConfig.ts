import { readFileSync } from "node:fs";
import * as path from "node:path";

/**
 * What Wasp generates from the app for the Vite plugin. Written by
 * `Wasp.Generator.SdkGenerator.Client.VitePluginG`, so keep the two in sync.
 */
export type GeneratedViteConfig = {
  baseDir: string;
  clientBuildDir: string;
  clientPortEnvVarName: string;
  clientEnvFileName: string;
  clientEnvSchemaValidationModulePath: string;
  srcDir: string;
  srcTsConfigPath: string;
  clientEntryPointPath: string;
  routesEntryPointPath: string;
  ssrEntryPointPath: string;
  ssrPaths: string[];
  spaFallbackFile: string;
  /**
   * Maps the ID of a virtual user module to the user's module, relative to
   * the project dir.
   *
   * @example
   * virtualUserModules["virtual:wasp/user/env"] // => "./src/env"
   */
  virtualUserModules: Record<string, string>;
};

const generatedViteDirInSdkDir = "client/vite";
const generatedViteConfigFileName = "config.json";
const virtualFilesDirInGeneratedViteDir = "virtual-files/files";

export function getGeneratedViteDir(sdkDir: string): string {
  return path.join(sdkDir, generatedViteDirInSdkDir);
}

export function readGeneratedViteConfig(
  generatedViteDir: string,
): GeneratedViteConfig {
  const configPath = path.join(generatedViteDir, generatedViteConfigFileName);
  try {
    return JSON.parse(readFileSync(configPath, "utf-8"));
  } catch (error) {
    throw new Error(
      `Couldn't read ${configPath}. Wasp generates it when it compiles your app, so run \`wasp compile\` first.`,
      { cause: error },
    );
  }
}

/** The generated file of a virtual file, e.g. the one for `/@wasp/routes.tsx`. */
export function getGeneratedVirtualFilePath(
  generatedViteDir: string,
  virtualFileId: string,
): string {
  return path.join(
    generatedViteDir,
    virtualFilesDirInGeneratedViteDir,
    path.basename(virtualFileId),
  );
}

/** Reads a generated virtual file, e.g. the one for `/@wasp/routes.tsx`. */
export function readGeneratedVirtualFile(
  generatedViteDir: string,
  virtualFileId: string,
): string {
  return readFileSync(
    getGeneratedVirtualFilePath(generatedViteDir, virtualFileId),
    "utf-8",
  );
}
