import { waspSays } from "../../../../common/terminal.js";
import { getTomlFilePath, tomlExistsInProject } from "../../tomlFile.js";
import { createDb } from "../createDb/createDb.js";
import { deploy } from "../deploy/deploy.js";
import { setup } from "../setup/setup.js";
import { LaunchCmdOptions } from "./LaunchCmdOptions.js";

export async function launch(
  basename: string,
  region: string,
  cmdOptions: LaunchCmdOptions,
): Promise<void> {
  waspSays("Launching your Wasp app to Fly.io!");

  const tomlFilePath = getTomlFilePath(cmdOptions);
  if (tomlExistsInProject(tomlFilePath)) {
    throw new Error(
      `${tomlFilePath} already exists. The launch command is intended to be run one time on a new Fly project. Please try a different command.`,
    );
  }

  await setup(basename, region, cmdOptions);

  await createDb(region, cmdOptions);

  await deploy(cmdOptions);
}
