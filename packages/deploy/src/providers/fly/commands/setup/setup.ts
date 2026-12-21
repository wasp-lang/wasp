import { $, cd, chalk, question } from "zx";

import { getAppUrl } from "../../../../common/appUrl.js";
import { getFullCommandName } from "../../../../common/commander.js";
import { generateRandomHexString } from "../../../../common/random.js";
import { waspSays } from "../../../../common/terminal.js";
import { ensureWaspProjectIsBuilt } from "../../../../common/waspBuild.js";
import {
  getClientBaseDir,
  getDeploymentDir,
} from "../../../../common/waspProject.js";
import {
  createDeploymentInstructions,
  DeploymentInstructions,
} from "../../DeploymentInstructions.js";
import { getFlyAppUrl } from "../../flyAppUrl.js";
import { createFlyDbCommand } from "../../index.js";
import {
  addTopLevelLineToLocalToml,
  copyLocalTomlToProject,
  deleteLocalToml,
  doesLocalTomlContainLine,
  getTomlFilePath,
  replaceLineInLocalToml,
  tomlExistsInProject,
} from "../../tomlFile.js";
import { SetupCmdOptions } from "./SetupCmdOptions.js";

const internalPortOptionRegex = /internal_port = \d+/g;
const appPort = 8080;
// When Fly stops the app, it waits this long before killing it. The app needs
// time to finish the requests and jobs in progress, and by default Fly only
// gives it 5 seconds. Keep it longer than
// `Wasp.Generator.DockerGenerator.shutdownTimeoutSeconds`.
const killTimeoutSeconds = 30;

export async function setup(
  baseName: string,
  region: string,
  cmdOptions: SetupCmdOptions,
): Promise<void> {
  waspSays("Setting up your Wasp app with Fly.io!");

  await ensureWaspProjectIsBuilt(cmdOptions);

  const tomlFilePath = getTomlFilePath(cmdOptions);
  const deploymentInstructions = createDeploymentInstructions({
    baseName,
    region,
    cmdOptions,
    tomlFilePath,
  });

  if (tomlExistsInProject(tomlFilePath)) {
    waspSays(`${tomlFilePath} exists. Skipping app setup.`);
  } else {
    await setupApp(deploymentInstructions);
  }

  waspSays(
    `Don't forget to create your database by running "${getFullCommandName(createFlyDbCommand)}".`,
  );
}

async function setupApp(
  deploymentInstructions: DeploymentInstructions<SetupCmdOptions>,
) {
  waspSays(`Setting up app with name ${deploymentInstructions.flyAppName}`);

  cd(getDeploymentDir(deploymentInstructions.cmdOptions.waspProjectDir));
  deleteLocalToml();

  const launchArgs = [
    "--name",
    deploymentInstructions.flyAppName,
    "--region",
    deploymentInstructions.region,
  ];

  if (deploymentInstructions.cmdOptions.org) {
    launchArgs.push("--org", deploymentInstructions.cmdOptions.org);
  }

  // This creates the fly.toml file, but does not attempt to deploy.
  await $`flyctl launch --no-deploy ${launchArgs}`;

  const minMachinesOptionRegex = /min_machines_running = 0/g;

  if (!doesLocalTomlContainLine(minMachinesOptionRegex)) {
    await question(`\n⚠️  There was a possible issue setting up your app.
We tried modifying your fly.toml to set ${chalk.bold(
      "min_machines_running = 1",
    )}, but couldn't find the option ${chalk.bold("min_machines_running")} in the fly.toml.

We advise that you additionally check what is the value for "minimal number of machines running" on Fly
for this app and confirm that it is set to the value you are OK with.

Be aware that if it is set to 0, your app will shut down when there are no requests,
which might be an issue for you if you have recurring Jobs or some other processes that need to keep
running even without external input, in which case we advise keeping "minimal number
of machines running" setting at a number larger than zero.

Contact the Wasp Team at our Discord server if you need help with this: https://discord.gg/rzdnErX

Press any key to continue or Ctrl+C to cancel.`);
  } else {
    replaceLineInLocalToml(minMachinesOptionRegex, "min_machines_running = 1");
  }

  if (!doesLocalTomlContainLine(internalPortOptionRegex)) {
    await question(`\n⚠️  There was an issue setting up your app.
We tried modifying your fly.toml to set ${chalk.bold(
      `internal_port = ${appPort}`,
    )}, but couldn't find the option ${chalk.bold("internal_port")} in the fly.toml.

This means your app might not be accessible.

Contact the Wasp Team at our Discord server if you need help with this: https://discord.gg/rzdnErX

Press any key to continue or Ctrl+C to cancel.`);
  } else {
    replaceLineInLocalToml(
      internalPortOptionRegex,
      `internal_port = ${appPort}`,
    );
  }

  addTopLevelLineToLocalToml(`kill_timeout = '${killTimeoutSeconds}s'`);

  copyLocalTomlToProject(deploymentInstructions.tomlFilePath);

  const jwtSecret = generateRandomHexString();
  const mcpSecret = generateRandomHexString();

  const appUrl = getAppUrl(
    getFlyAppUrl(deploymentInstructions.flyAppName),
    await getClientBaseDir(deploymentInstructions.cmdOptions),
  );

  const secretsArgs = [
    `JWT_SECRET=${jwtSecret}`,
    `MCP_SECRET=${mcpSecret}`,
    // NOTE: Normally these would just be envars, but flyctl
    // doesn't provide a way to set envars that persist to fly.toml.
    `PORT=${appPort}`,
    `WASP_WEB_CLIENT_URL=${appUrl}`,
    `WASP_SERVER_URL=${appUrl}`,
  ];

  if (deploymentInstructions.cmdOptions.serverSecret.length > 0) {
    deploymentInstructions.cmdOptions.serverSecret.forEach((secret) => {
      secretsArgs.push(secret);
    });
  }

  await $`flyctl secrets set ${secretsArgs}`;

  console.log(""); // `flyctl secrets` does not produce it's own newline.
  waspSays("App setup complete!");
}
