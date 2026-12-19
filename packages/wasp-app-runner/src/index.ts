import { readdir, readFile } from "fs/promises";
import path from "path";
import {
  parseArgs,
  type DockerImageName,
  type Mode,
  type PathToApp,
  type WaspCliCmd,
} from "./args.js";
import { startAppInBuildMode } from "./build/index.js";
import { DbType } from "./db/index.js";
import { defaultPostgresDbImage } from "./db/postgres.js";
import { checkDependencies } from "./dependencies.js";
import { startAppInDevMode } from "./dev/index.js";
import { createLogger } from "./logging.js";
import { installDependencies } from "./packageManager.js";
import { waspInfo, waspInstall } from "./waspCli.js";

const logger = createLogger("main");

export async function main(): Promise<void> {
  const { mode, waspCliCmd, pathToApp, dbImage } = parseArgs();

  try {
    await runWaspApp({
      mode,
      waspCliCmd,
      pathToApp,
      dbImage,
    });
  } catch (error: unknown) {
    if (error instanceof Error) {
      logger.error(`Fatal error: ${error.message}`);
    } else {
      logger.error(`Fatal error: ${error}`);
    }
    process.exit(1);
  }
}

async function runWaspApp({
  mode,
  waspCliCmd,
  pathToApp,
  dbImage: dbImageArg,
}: {
  mode: Mode;
  waspCliCmd: WaspCliCmd;
  pathToApp: PathToApp;
  dbImage?: DockerImageName;
}): Promise<void> {
  await checkDependencies();

  if (await dependsOnWaspPackage(pathToApp)) {
    await installDependencies({ pathToApp });
  } else if (await isWaspTypescriptConfigProject(pathToApp)) {
    // Wasp before 0.27 installs the dependencies of TS config projects itself.
    await waspInstall({ waspCliCmd, pathToApp });
  }

  const { appName, dbType } = await waspInfo({
    waspCliCmd,
    pathToApp,
  });

  if (dbImageArg && dbType !== DbType.Postgres) {
    logger.error(
      `The --db-image option is only valid when using PostgreSQL as the database.`,
    );
    process.exit(1);
  }
  const dbImage = dbImageArg ?? defaultPostgresDbImage;

  logger.info(
    `Starting "${appName}" app (mode: ${mode}) using "${[waspCliCmd.cmd, ...waspCliCmd.args].join(" ")}" command`,
  );

  switch (mode) {
    case "dev":
      await startAppInDevMode({
        waspCliCmd,
        pathToApp,
        appName,
        dbType,
        dbImage,
      });
      break;

    case "build":
      await startAppInBuildMode({
        waspCliCmd,
        pathToApp,
        appName,
        dbType,
        dbImage,
      });
      break;

    default:
      mode satisfies never;
  }
}

async function dependsOnWaspPackage(pathToApp: PathToApp): Promise<boolean> {
  const packageJsonPath = path.join(pathToApp, "package.json");
  try {
    const packageJson: {
      dependencies?: Record<string, string>;
      devDependencies?: Record<string, string>;
    } = JSON.parse(await readFile(packageJsonPath, "utf8"));
    return (
      "@wasp/wasp" in (packageJson.dependencies ?? {}) ||
      "@wasp/wasp" in (packageJson.devDependencies ?? {})
    );
  } catch (error) {
    logger.error(`Failed to read ${packageJsonPath}: ${error}`);
    process.exit(1);
  }
}

async function isWaspTypescriptConfigProject(pathToApp: PathToApp) {
  try {
    const files = await readdir(pathToApp);
    return files.some((file) => file.endsWith(".wasp.ts"));
  } catch (error) {
    logger.error(`Failed to read directory ${pathToApp}: ${error}`);
    process.exit(1);
  }
}
