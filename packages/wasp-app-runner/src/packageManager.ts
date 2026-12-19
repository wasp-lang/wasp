import * as fs from "node:fs";
import * as path from "node:path";
import type { PathToApp } from "./args.js";
import { createLogger } from "./logging.js";
import { spawnAndCollectOutput } from "./process.js";

export async function installDependencies({
  pathToApp,
}: {
  pathToApp: PathToApp;
}): Promise<void> {
  const packageManager = detectProjectPackageManager(pathToApp);
  const logger = createLogger(`${packageManager}-install`);
  const { stderrData, exitCode } = await spawnAndCollectOutput({
    name: `${packageManager}-install`,
    cmd: packageManager,
    args: ["install"],
    cwd: pathToApp,
  });

  if (exitCode !== 0) {
    logger.error(`Failed to install Wasp project dependencies: ${stderrData}`);
    process.exit(1);
  }
}

/**
 * Finds the package manager the way Wasp does, so that the dependencies are
 * installed with the one that Wasp then runs.
 *
 * Keep in sync with `Wasp.Node.PackageManager.Detection` in waspc.
 */
function detectProjectPackageManager(pathToApp: string): PackageManagerName {
  const projectDir = path.resolve(pathToApp);
  return (
    detectInProjectRootDir(projectDir) ??
    detectInParentWorkspaceRootDirs(projectDir) ??
    detectFromUserAgent() ??
    DEFAULT_PACKAGE_MANAGER_NAME
  );
}

/** A package manager's executable name. */
type PackageManagerName =
  (typeof PACKAGE_MANAGERS_BY_DETECTION_PRIORITY)[number]["name"];

interface PackageManager {
  name: string;
  lockfiles: readonly string[];
  configFiles: readonly string[];
  installMetadataFiles: readonly string[];
}

/** When files of several package managers exist, the earlier one wins. */
const PACKAGE_MANAGERS_BY_DETECTION_PRIORITY = [
  {
    name: "pnpm",
    lockfiles: ["pnpm-lock.yaml"],
    configFiles: ["pnpm-workspace.yaml"],
    installMetadataFiles: ["node_modules/.modules.yaml"],
  },
  {
    name: "yarn",
    lockfiles: ["yarn.lock"],
    configFiles: [".yarnrc.yml"],
    installMetadataFiles: [
      "node_modules/.yarn-state.yml",
      "node_modules/.yarn-integrity",
      ".pnp.cjs",
    ],
  },
  {
    name: "bun",
    lockfiles: ["bun.lock", "bun.lockb"],
    configFiles: [],
    installMetadataFiles: [],
  },
  {
    name: "npm",
    lockfiles: ["package-lock.json", "npm-shrinkwrap.json"],
    configFiles: [],
    installMetadataFiles: ["node_modules/.package-lock.json"],
  },
] as const satisfies readonly PackageManager[];

const DEFAULT_PACKAGE_MANAGER_NAME: PackageManagerName = "npm";

function detectInProjectRootDir(
  projectRootDir: string,
  packageJson: PackageJson | undefined = readPackageJsonIfValid(projectRootDir),
): PackageManagerName | undefined {
  // E.g. `"packageManager": "pnpm@9.12.1+sha512..."`.
  const packageManagerField = packageJson?.packageManager?.split("@")[0];
  // The first alternative is the project's preference.
  const devEnginesField = [packageJson?.devEngines?.packageManager].flat()[0]
    ?.name;
  return (
    parsePackageManagerName(packageManagerField) ??
    parsePackageManagerName(devEnginesField) ??
    detectFromFiles(projectRootDir, ({ configFiles }) => configFiles) ??
    detectFromFiles(projectRootDir, ({ lockfiles }) => lockfiles) ??
    detectFromFiles(
      projectRootDir,
      ({ installMetadataFiles }) => installMetadataFiles,
    )
  );
}

function detectInParentWorkspaceRootDirs(
  projectDir: string,
): PackageManagerName | undefined {
  for (const parentDir of getParentDirsUpToRepositoryRoot(projectDir)) {
    const packageJson = readPackageJsonIfValid(parentDir);
    const isWorkspaceRoot =
      packageJson?.workspaces !== undefined ||
      fs.existsSync(path.join(parentDir, "pnpm-workspace.yaml"));
    const packageManagerName = isWorkspaceRoot
      ? detectInProjectRootDir(parentDir, packageJson)
      : undefined;
    if (packageManagerName !== undefined) {
      return packageManagerName;
    }
  }
  return undefined;
}

/**
 * Package managers set `npm_config_user_agent` for every process they spawn,
 * e.g. to `pnpm/9.13.2 npm/? node/v22.11.0 darwin arm64`.
 */
function detectFromUserAgent(): PackageManagerName | undefined {
  return parsePackageManagerName(
    process.env.npm_config_user_agent?.split(" ")[0]?.split("/")[0],
  );
}

function detectFromFiles(
  projectRootDir: string,
  getFiles: (packageManager: PackageManager) => readonly string[],
): PackageManagerName | undefined {
  return PACKAGE_MANAGERS_BY_DETECTION_PRIORITY.find((packageManager) =>
    getFiles(packageManager).some((file) =>
      fs.existsSync(path.join(projectRootDir, file)),
    ),
  )?.name;
}

/** Stops at the filesystem root or at the git repository root dir. */
function getParentDirsUpToRepositoryRoot(dir: string): string[] {
  const parentDir = path.dirname(dir);
  // `.git` is a directory in a normal clone and a file in a git worktree.
  const isRepositoryRoot = fs.existsSync(path.join(dir, ".git"));
  return parentDir === dir || isRepositoryRoot
    ? []
    : [parentDir, ...getParentDirsUpToRepositoryRoot(parentDir)];
}

function parsePackageManagerName(
  name: string | undefined,
): PackageManagerName | undefined {
  return PACKAGE_MANAGERS_BY_DETECTION_PRIORITY.find(
    (packageManager) => packageManager.name === name,
  )?.name;
}

/** The fields that say which package manager a project uses. */
interface PackageJson {
  packageManager?: string;
  devEngines?: {
    packageManager?: DevEnginePackageManager | DevEnginePackageManager[];
  };
  workspaces?: string[] | { packages?: string[] };
}

interface DevEnginePackageManager {
  name: string;
}

/** Wasp looks for the other signs when it can't read the package.json. */
function readPackageJsonIfValid(dir: string): PackageJson | undefined {
  try {
    return JSON.parse(fs.readFileSync(path.join(dir, "package.json"), "utf8"));
  } catch {
    return undefined;
  }
}
