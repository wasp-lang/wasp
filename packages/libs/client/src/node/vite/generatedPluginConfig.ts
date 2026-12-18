/** The app-specific config of the Wasp Vite plugin. */
export type GeneratedPluginConfig = {
  /** URL path that the app is served from. */
  baseDir: string;
  clientPortEnvVarName: string;

  /** Paths relative to the Vite root. */
  clientBuildDir: string;
  clientEnvFileName: string;
  clientEnvSchemaValidationModulePath: string;
  srcDir: string;

  /** Path relative to the current working directory. */
  srcTsConfigPath: string;

  /** Virtual file IDs. Each basename is a file in the virtual files dir. */
  clientEntryPointPath: string;
  routesEntryPointPath: string;
  ssrEntryPointPath: string;

  /** URL paths of the routes to prerender. */
  ssrPaths: string[];
  /** Path relative to `clientBuildDir`. */
  spaFallbackFile: string;

  depsExcludedFromOptimization: string[];
  /**
   * Maps the ID of a virtual user module to the user's module, relative to
   * the Vite root.
   *
   * @example
   * virtualUserModules["virtual:wasp/user/env"] // => "./src/env"
   */
  virtualUserModules: { [virtualUserModuleId: string]: string };
};
