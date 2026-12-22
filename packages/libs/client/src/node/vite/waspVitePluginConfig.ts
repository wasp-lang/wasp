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

  depsExcludedFromOptimization: string[];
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
