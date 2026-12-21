import { CommonCmdOptions } from "./CommonCmdOptions.js";

export type DeploymentInstructions<CmdOptions extends CommonCmdOptions> =
  Readonly<{
    baseName: string;
    region?: string;
    cmdOptions: CmdOptions;
    tomlFilePath: string;
    flyAppName: string;
    dbName: string;
  }>;

export function createDeploymentInstructions<
  CmdOptions extends CommonCmdOptions,
>({
  baseName,
  cmdOptions,
  tomlFilePath,
  region,
}: {
  baseName: string;
  region?: string;
  cmdOptions: CmdOptions;
  tomlFilePath: string;
}): DeploymentInstructions<CmdOptions> {
  return Object.freeze({
    baseName,
    region,
    cmdOptions,
    tomlFilePath,
    // The suffix is from when the client was a separate app. We kept it so
    // apps from back then keep their address, secrets and database.
    flyAppName: `${baseName}-server`,
    dbName: `${baseName}-db`,
  });
}
