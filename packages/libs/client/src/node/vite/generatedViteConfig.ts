/**
 * The data that Wasp generates from the app for the Vite plugin. Written by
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
  depsExcludedFromOptimization: string[];
  /**
   * Maps the ID of a virtual user module to the user's module, relative to
   * the project dir.
   *
   * @example
   * virtualUserModules["virtual:wasp/user/env"] // => "./src/env"
   */
  virtualUserModules: Record<string, string>;
};
