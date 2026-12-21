import { getAppUrl } from "../../../../common/appUrl.js";
import { WaspProjectDir } from "../../../../common/brandedTypes.js";
import {
  clientEnvBuildArgName,
  getClientEnvAsDotEnv,
} from "../../../../common/clientEnv.js";
import { getFullCommandName } from "../../../../common/commander.js";
import {
  displayWaspRocketImage,
  waspSays,
} from "../../../../common/terminal.js";
import { ensureWaspProjectIsBuilt } from "../../../../common/waspBuild.js";
import {
  getClientBaseDir,
  getDeploymentDir,
} from "../../../../common/waspProject.js";
import {
  RailwayCliExe,
  RailwayProjectId,
  RailwayProjectName,
  ServerServiceName,
} from "../../brandedTypes.js";
import {
  createDeploymentInstructions,
  DeploymentInstructions,
} from "../../DeploymentInstructions.js";
import { railwaySetupCommand } from "../../index.js";
import { appPort } from "../../ports.js";
import { writeRailwayConfig } from "../../railwayConfig.js";
import { linkRailwayProjectToWaspProjectDir } from "../../railwayProject/cli.js";
import {
  getRailwayProjectStatus,
  ProjectStatus,
} from "../../railwayProject/index.js";
import { RailwayProject } from "../../railwayProject/RailwayProject.js";
import { assertServiceHasWholeApp } from "../../railwayService/layout.js";
import { generateServiceUrl } from "../../railwayService/url.js";
import { setServiceVariable } from "../../railwayService/variables.js";
import {
  deployServiceWithStreamingLogs,
  ServiceDeploymentStatus,
} from "./common.js";
import { DeployCmdOptions } from "./DeployCmdOptions.js";

export async function deploy(
  projectName: RailwayProjectName,
  options: DeployCmdOptions,
): Promise<void> {
  const deploymentInstructions = createDeploymentInstructions(
    projectName,
    options,
  );

  const project = await ensureRailwayProjectForDirectory({
    projectName,
    waspProjectDir: options.waspProjectDir,
    existingProjectId: options.existingProjectId,
    railwayExe: options.railwayExe,
  });

  const { serverServiceName } = deploymentInstructions;
  if (!project.doesServiceExist(serverServiceName)) {
    throw new Error(
      `Railway service "${serverServiceName}" does not exist. Run "${getFullCommandName(railwaySetupCommand)}" first.`,
    );
  }
  await assertServiceHasWholeApp(serverServiceName, options);

  waspSays("Deploying your Wasp app to Railway!");

  await ensureWaspProjectIsBuilt(options);

  await deployApp(deploymentInstructions);
}

async function deployApp({
  cmdOptions: options,
  serverServiceName,
}: DeploymentInstructions<DeployCmdOptions>): Promise<void> {
  const clientBaseDir = await getClientBaseDir(options);
  const deploymentDir = getDeploymentDir(options.waspProjectDir);

  await storeClientEnvOnService(serverServiceName, options);

  writeRailwayConfig(deploymentDir, clientBaseDir);

  const deploymentStatus = await deployServiceWithStreamingLogs(
    {
      name: serverServiceName,
      dirToDeploy: deploymentDir,
    },
    options,
  );

  displayWaspRocketImage();

  const appUrl = getAppUrl(
    await generateServiceUrl(serverServiceName, appPort, options),
    clientBaseDir,
  );
  const messages: Record<ServiceDeploymentStatus, string> = {
    [ServiceDeploymentStatus.SUCCESS]: `Your Wasp app has been deployed! It is accessible at: ${appUrl}`,
    [ServiceDeploymentStatus.FAILED_TO_STREAM_LOGS]: `Deployment started, but failed to stream build logs. Your Wasp app should be accessible at: ${appUrl}`,
  };
  waspSays(messages[deploymentStatus]);
}

// Railway has no option to pass build arguments, but it takes their values from
// the variables of the service.
async function storeClientEnvOnService(
  serverServiceName: ServerServiceName,
  options: DeployCmdOptions,
): Promise<void> {
  const clientEnv = getClientEnvAsDotEnv();
  if (clientEnv === null) {
    waspSays(
      `No client env vars given, using the ones from the last deployment, if any (variable ${clientEnvBuildArgName} on Railway).`,
    );
    return;
  }
  await setServiceVariable(
    serverServiceName,
    { name: clientEnvBuildArgName, value: clientEnv },
    options,
  );
}

async function ensureRailwayProjectForDirectory({
  railwayExe,
  projectName,
  waspProjectDir,
  existingProjectId,
}: {
  railwayExe: RailwayCliExe;
  projectName: RailwayProjectName;
  waspProjectDir: WaspProjectDir;
  existingProjectId?: RailwayProjectId;
}): Promise<RailwayProject> {
  const { status, project } = await getRailwayProjectStatus({
    projectName,
    waspProjectDir,
    railwayExe,
    existingProjectId,
  });

  switch (status) {
    case ProjectStatus.EXISTING_PROJECT_ALREADY_LINKED:
      waspSays(`Using already linked project: "${projectName}"`);
      return project;

    case ProjectStatus.EXISTING_PROJECT_SHOULD_BE_LINKED:
      waspSays(
        `Linking Railway project with name "${project.name}" to project directory.`,
      );
      return linkRailwayProjectToWaspProjectDir(project, {
        railwayExe,
        waspProjectDir,
      });

    case ProjectStatus.MISSING_PROJECT:
      throw new Error(
        `No Railway project found. Run ${getFullCommandName(railwaySetupCommand)} first or provide an existing project ID with "--existing-project-id" option.`,
      );

    default:
      status satisfies never;
      throw new Error(`Unhandled status: ${status}`);
  }
}
