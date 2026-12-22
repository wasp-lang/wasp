import { $, cd } from "zx";

import { waspSays } from "../../../../common/terminal.js";
import { ensureWaspProjectIsBuilt } from "../../../../common/waspBuild.js";
import { getDeploymentDir } from "../../../../common/waspProject.js";
import { CommonCmdOptions } from "../../CommonCmdOptions.js";
import {
  copyLocalTomlToProject,
  copyProjectTomlLocally,
  deleteLocalToml,
  getTomlFilePath,
  localTomlExists,
  tomlExistsInProject,
} from "../../tomlFile.js";

// Runs a command by copying down the project toml file, executing it, and copying it back up (just in case).
// If the toml file does not exist, some commands will not run with additional args (e.g. -a <appname>).
export async function cmd(
  flyctlArgs: string[],
  cmdOptions: CommonCmdOptions,
): Promise<void> {
  if (cmdOptions.org) {
    flyctlArgs.push("--org", cmdOptions.org);
  }

  waspSays(`Running command: flyctl ${flyctlArgs.join(" ")}`);

  await ensureWaspProjectIsBuilt(cmdOptions);

  const tomlFilePath = getTomlFilePath(cmdOptions);

  cd(getDeploymentDir(cmdOptions.waspProjectDir));
  deleteLocalToml();
  if (tomlExistsInProject(tomlFilePath)) {
    copyProjectTomlLocally(tomlFilePath);
  }

  await $`flyctl ${flyctlArgs}`;

  if (localTomlExists()) {
    copyLocalTomlToProject(tomlFilePath);
  }
}
