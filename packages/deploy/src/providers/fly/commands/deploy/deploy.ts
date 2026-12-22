import { $, cd } from "zx";

import { getAppUrl } from "../../../../common/appUrl.js";
import {
  appUrlBuildArgName,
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
import { getFlyAppUrl } from "../../flyAppUrl.js";
import { secretExists } from "../../flyCli.js";
import { flySetupCommand } from "../../index.js";
import {
  copyLocalTomlToProject,
  copyProjectTomlLocally,
  getAppNameFromToml,
  getTomlFilePath,
  tomlExistsInProject,
} from "../../tomlFile.js";
import { DeployCmdOptions } from "./DeployCmdOptions.js";

export async function deploy(cmdOptions: DeployCmdOptions): Promise<void> {
  waspSays("Deploying your Wasp app to Fly.io!");

  const tomlFilePath = getTomlFilePath(cmdOptions);
  if (!tomlExistsInProject(tomlFilePath)) {
    throw new Error(
      `${tomlFilePath} missing. Perhaps you need to run "${getFullCommandName(
        flySetupCommand,
      )}" first?`,
    );
  }

  await ensureWaspProjectIsBuilt(cmdOptions);

  cd(getDeploymentDir(cmdOptions.waspProjectDir));
  copyProjectTomlLocally(tomlFilePath);

  // Make sure we have a DATABASE_URL present. If not, they need to create/attach their DB first.
  const databaseUrlSet = await secretExists("DATABASE_URL");
  if (!databaseUrlSet) {
    throw new Error(
      "Your app does not have a DATABASE_URL secret set. Perhaps you need to create or attach your database?",
    );
  }

  await $`flyctl deploy ${getFlyDeployArgs(cmdOptions, getClientEnvAsDotEnv(), process.env[appUrlBuildArgName])}`;

  // NOTE: Deploy is not expected to update the toml file, but doing this just in case.
  // However, if it does and we fail to copy it back, we would be in an inconsistent state.
  // TODO: Consider how to best handle this situation across all operations.
  copyLocalTomlToProject(tomlFilePath);

  displayWaspRocketImage();
  const appUrl = getAppUrl(
    getFlyAppUrl(getAppNameFromToml(tomlFilePath)),
    await getClientBaseDir(cmdOptions),
  );
  waspSays(`Your Wasp app has been deployed! It is accessible at: ${appUrl}`);
}

export function getFlyDeployArgs(
  { buildLocally }: Pick<DeployCmdOptions, "buildLocally">,
  clientEnv: string | null,
  // Fly doesn't show the values of secrets, so we can't read the app's address
  // from the app. Users who want it in their prerendered pages pass it.
  appUrl?: string,
): string[] {
  return [
    buildLocally ? "--local-only" : "--remote-only",
    ...(clientEnv === null
      ? []
      : ["--build-arg", `${clientEnvBuildArgName}=${clientEnv}`]),
    ...(appUrl ? ["--build-arg", `${appUrlBuildArgName}=${appUrl}`] : []),
  ];
}
