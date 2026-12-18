/** The client app of a Wasp project, as the Wasp compiler describes it. */
export type ClientApp = {
  /** URL path that the app is served from. */
  baseDir: string;
  portEnvVarName: string;

  // Paths relative to the Vite root.
  srcDir: string;
  buildDir: string;

  /** Path relative to the current working directory. */
  srcTsConfigPath: string;

  env: {
    /** Name of the env file in the Vite root. */
    fileName: string;
    /** Path relative to the Vite root. */
    schemaValidationModulePath: string;
  };

  /** Virtual file IDs. Each basename is a file in the virtual files dir. */
  entryPoints: {
    client: string;
    routes: string;
    ssr: string;
  };

  prerender: {
    /** URL paths to prerender. */
    paths: string[];
    /** Path relative to `buildDir`. */
    spaFallbackFile: string;
  };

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
