import { WaspCliExe, WaspProjectDir } from "../../common/brandedTypes.js";
import {
  DbServiceName,
  RailwayCliExe,
  RailwayProjectName,
  ServerServiceName,
} from "./brandedTypes.js";
import {
  createRailwayDbServiceName,
  createRailwayServerServiceName,
} from "./railwayService/nameGenerator.js";

export type DeploymentInstructions<CmdOptions extends CommonCmdOptions> =
  Readonly<{
    projectName: RailwayProjectName;
    cmdOptions: CmdOptions;
    serverServiceName: ServerServiceName;
    dbServiceName: DbServiceName;
  }>;

export function createDeploymentInstructions<
  CmdOptions extends CommonCmdOptions,
>(
  projectName: RailwayProjectName,
  cmdOptions: CmdOptions,
): DeploymentInstructions<CmdOptions> {
  return Object.freeze({
    projectName,
    cmdOptions,
    serverServiceName: createRailwayServerServiceName(projectName),
    dbServiceName: createRailwayDbServiceName(),
  });
}

// These common cmd options are similar to the ones for the Fly provider:
// We use both the Wasp CLI, Wasp project directory, and the provider CLI (Railway CLI).
export interface CommonCmdOptions {
  waspExe: WaspCliExe;
  railwayExe: RailwayCliExe;
  waspProjectDir: WaspProjectDir;
}

export interface SecretsOptions {
  serverSecret: string[];
}
