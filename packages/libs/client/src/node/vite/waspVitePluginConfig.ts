export type WaspVitePluginConfig = {
  baseDir: string;
  srcDir: string;
  /** Directory with the files the built app serves to browsers. */
  clientBuildDir: string;

  portEnvVarName: string;
  env: {
    fileName: string;
    schemaValidationModulePath: string;
  };

  prerender: {
    paths: string[];
    /** Path relative to `clientBuildDir`. */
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
  virtualUserModuleMap: VirtualUserModuleMap;

  server: WaspServerConfig;
};

/** All paths are relative to the Wasp project directory, unless said otherwise. */
export type WaspServerConfig = {
  /** Directory of the generated server. It is also the root of the Nitro app. */
  rootDir: string;
  /** Directory of the built app. Contains `clientBuildDir`. */
  buildDir: string;
  sdkDir: string;
  /**
   * Files that change with things that the running server can't reload (e.g. new
   * env vars or npm packages).
   */
  devRestartFilePaths: string[];

  /**
   * Wasp's own routes under `baseDir`, e.g. `/auth`. Wasp owns everything under
   * them, too.
   */
  waspRoutes: string[];

  startupPluginPath: string;
  expressHandlerPath: string;
  notFoundHandlerPath: string;
  /** Renders the pages in development and when prerendering. */
  ssrPageRendererPath: string;
  /** Returns the already rendered page in the built app. */
  builtPageRendererPath: string;
  webSocket?: {
    /** Route under `baseDir`, e.g. `/socket.io`. */
    route: string;
    upgradeHandlerPath: string;
    pollingHandlerPath: string;
  };

  /** Packages the built server needs, but doesn't import. */
  traceDeps: string[];
  virtualUserModuleMap: VirtualUserModuleMap;
};

export type VirtualUserModuleMap = { [virtualUserModuleId: string]: string };
