import { readFileSync } from "node:fs";
import * as path from "node:path";

/**
 * What Wasp generates from the app for the Vite plugin. Written by
 * `Wasp.Generator.SdkGenerator.Client.VitePluginG`, so keep the two in sync.
 */
export type WaspVitePluginConfig = {
  baseDir: string;
  srcDir: string;
  buildDir: string;
  srcTsConfigPath: string;

  portEnvVarName: string;
  env: {
    fileName: string;
    schemaValidationModulePath: string;
  };

  prerender: {
    paths: string[];
    /** Path relative to `buildDir`. */
    spaFallbackFile: string;
  };

  ssrNoExternal: string[];

  virtualWaspModuleIds: {
    clientEntry: string;
    routes: string;
    ssrEntry: string;
  };
  /**
   * Maps virtual module IDs (pointing to user's client modules)
   * to their relative import paths from the client project root.
   */
  virtualUserModuleMap: { [virtualUserModuleId: string]: string };
};

const generatedViteDirInSdkDir = "client/vite";
const waspVitePluginConfigFileName = "waspVitePluginConfig.json";
const virtualFilesDirInGeneratedViteDir = "virtual-files";

export function getGeneratedViteDir(sdkDir: string): string {
  return path.join(sdkDir, generatedViteDirInSdkDir);
}

export function readWaspVitePluginConfig(
  generatedViteDir: string,
): WaspVitePluginConfig {
  const configPath = path.join(generatedViteDir, waspVitePluginConfigFileName);
  try {
    return JSON.parse(readFileSync(configPath, "utf-8"));
  } catch (error) {
    throw new Error(
      `Couldn't read ${configPath}. Wasp generates it when it compiles your app, so run \`wasp compile\` first.`,
      { cause: error },
    );
  }
}

export function getVirtualFilesDir(generatedViteDir: string): string {
  return path.join(generatedViteDir, virtualFilesDirInGeneratedViteDir);
}
