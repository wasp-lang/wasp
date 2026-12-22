import { getAppUrl } from "../../../../common/appUrl.js";
import { WaspProjectDir } from "../../../../common/brandedTypes.js";
import { generateRandomHexString } from "../../../../common/random.js";
import { waspSays } from "../../../../common/terminal.js";
import { ensureWaspProjectIsBuilt } from "../../../../common/waspBuild.js";
import {
  getClientBaseDir,
  getDeploymentDir,
} from "../../../../common/waspProject.js";
import { createCommandWithCwd, runJsonCommand } from "../../../../common/zx.js";
import { getAppServiceSettings } from "../../appServiceSettings.js";
import {
  RailwayCliExe,
  RailwayProjectId,
  RailwayProjectName,
} from "../../brandedTypes.js";
import {
  createDeploymentInstructions,
  DeploymentInstructions,
} from "../../DeploymentInstructions.js";
import { getRailwayEnvVarValueReference } from "../../env.js";
import { RailwayCliServiceSchema } from "../../jsonOutputSchemas.js";
import { appPort } from "../../ports.js";
import { getLinkedEnvironmentId } from "../../railwayEnvironment/cli.js";
import {
  initRailwayProject,
  linkRailwayProjectToWaspProjectDir,
} from "../../railwayProject/cli.js";
import {
  getRailwayProjectStatus,
  ProjectStatus,
} from "../../railwayProject/index.js";
import { RailwayProject } from "../../railwayProject/RailwayProject.js";
import {
  assertDatabaseServiceHasVolume,
  createDatabaseService,
} from "../../railwayService/database.js";
import { waitForServiceDeploymentSuccess } from "../../railwayService/deployment.js";
import { setServiceInstanceDeploySettings } from "../../railwayService/serviceInstance.js";
import { generateServiceUrl } from "../../railwayService/url.js";
import { SetupCmdOptions } from "./SetupCmdOptions.js";

export async function setup(
  projectName: RailwayProjectName,
  options: SetupCmdOptions,
): Promise<void> {
  waspSays("Setting up your Wasp app with Railway!");

  const deploymentInstructions = createDeploymentInstructions(
    projectName,
    options,
  );

  const project = await setupRailwayProjectForDirectory({
    projectName,
    existingProjectId: options.existingProjectId,
    waspProjectDir: options.waspProjectDir,
    railwayExe: options.railwayExe,
    workspace: options.workspace,
  });

  await ensureWaspProjectIsBuilt(options);

  const dbService = project.findService(deploymentInstructions.dbServiceName);
  if (dbService) {
    waspSays("Postgres service already exists. Skipping database creation.");
    await assertDatabaseServiceHasVolume(
      dbService,
      options.dbVolumeMountPath,
      options,
    );
  } else {
    await setupDb(deploymentInstructions);
  }

  if (project.doesServiceExist(deploymentInstructions.serverServiceName)) {
    waspSays("App service already exists. Skipping app setup.");
  } else {
    await setupApp(deploymentInstructions);
  }
}

async function setupRailwayProjectForDirectory({
  railwayExe,
  projectName,
  waspProjectDir,
  existingProjectId,
  workspace,
}: {
  railwayExe: RailwayCliExe;
  projectName: RailwayProjectName;
  waspProjectDir: WaspProjectDir;
  existingProjectId?: RailwayProjectId;
  workspace?: string;
}): Promise<RailwayProject> {
  const { status, project } = await getRailwayProjectStatus({
    projectName,
    waspProjectDir,
    railwayExe,
    existingProjectId,
  });

  switch (status) {
    case ProjectStatus.EXISTING_PROJECT_ALREADY_LINKED:
      waspSays(
        `Project with name "${projectName}" already linked. Skipping project creation.`,
      );
      return project;

    case ProjectStatus.EXISTING_PROJECT_SHOULD_BE_LINKED:
      waspSays(`Linking project with name "${project.name}" to this directory`);
      return linkRailwayProjectToWaspProjectDir(project, {
        railwayExe,
        waspProjectDir,
      });

    case ProjectStatus.MISSING_PROJECT:
      waspSays(`Setting up Railway project with name "${projectName}"`);
      return initRailwayProject({
        projectName,
        railwayExe,
        waspProjectDir,
        workspace,
      });

    default:
      status satisfies never;
      throw new Error(`Unhandled status: ${status}`);
  }
}

async function setupDb({
  cmdOptions: options,
  dbServiceName,
}: DeploymentInstructions<SetupCmdOptions>): Promise<void> {
  waspSays(`Setting up database using image: ${options.dbImage}`);

  const environmentId = await getLinkedEnvironmentId(options);
  const dbService = await createDatabaseService({
    serviceName: dbServiceName,
    imageSpec: {
      image: options.dbImage,
      volumeMountPath: options.dbVolumeMountPath,
    },
    environmentId,
    railwayExe: options.railwayExe,
    waspProjectDir: options.waspProjectDir,
  });

  // The database service deploys asynchronously and `railway add` doesn't wait
  // for it. The app's service references the database's DATABASE_URL env
  // variable, and Railway references to a service that isn't fully set up
  // silently resolve to an empty string and never recover.
  await waitForServiceDeploymentSuccess(dbService, options);
}

async function setupApp({
  cmdOptions: options,
  serverServiceName,
  dbServiceName,
}: DeploymentInstructions<SetupCmdOptions>): Promise<void> {
  waspSays(`Setting up app with name ${serverServiceName}`);

  const deploymentDir = getDeploymentDir(options.waspProjectDir);
  const railwayCli = createCommandWithCwd(options.railwayExe, deploymentDir);

  // If we reference the service URL in its OWN env variables, we don't prefix it with the service name.
  const clientBaseDir = await getClientBaseDir(options);
  const appUrl = getAppUrl(
    `https://${getRailwayEnvVarValueReference("RAILWAY_PUBLIC_DOMAIN")}`,
    clientBaseDir,
  );
  const databaseUrl = getRailwayEnvVarValueReference("DATABASE_URL", {
    serviceName: dbServiceName,
  });
  const jwtSecret = generateRandomHexString();
  const mcpSecret = generateRandomHexString();
  const appService = await runJsonCommand(
    railwayCli,
    [
      "add",
      ["--service", serverServiceName],
      ["--variables", `PORT=${appPort}`],
      ["--variables", `JWT_SECRET=${jwtSecret}`],
      ["--variables", `MCP_SECRET=${mcpSecret}`],
      ["--variables", `WASP_SERVER_URL=${appUrl}`],
      ["--variables", `WASP_WEB_CLIENT_URL=${appUrl}`],
      ["--variables", `DATABASE_URL=${databaseUrl}`],
      ...options.serverSecret.map((secret) => ["--variables", secret]),
      "--json",
    ].flat(),
    RailwayCliServiceSchema,
  );

  // Only set here, so later deploys keep what the user changes in Railway.
  await setServiceInstanceDeploySettings(
    {
      serviceId: appService.id,
      environmentId: await getLinkedEnvironmentId(options),
    },
    getAppServiceSettings(clientBaseDir),
    options,
  );

  // The service needs a URL so it can be referenced in the
  // env variables, we can only generate it after the service is created.
  await generateServiceUrl(serverServiceName, appPort, options);

  waspSays("App setup complete!");
}
