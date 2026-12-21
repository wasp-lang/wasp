import * as z from "zod";
import { WaspProjectDir } from "../../../common/brandedTypes.js";
import { createCommandWithCwd, runJsonCommand } from "../../../common/zx.js";
import { RailwayCliExe, ServerServiceName } from "../brandedTypes.js";

const RailwayVariablesSchema = z.record(z.string(), z.unknown());

export async function getServiceVariables(
  serviceName: ServerServiceName,
  options: {
    railwayExe: RailwayCliExe;
    waspProjectDir: WaspProjectDir;
  },
): Promise<Record<string, unknown>> {
  const railwayCli = createCommandWithCwd(
    options.railwayExe,
    options.waspProjectDir,
  );
  return runJsonCommand(
    railwayCli,
    ["variable", "list", "--service", serviceName, "--json"],
    RailwayVariablesSchema,
  );
}

/**
 * Sets a variable that the service's next deployment will use.
 */
export async function setServiceVariable(
  serviceName: ServerServiceName,
  { name, value }: { name: string; value: string },
  options: {
    railwayExe: RailwayCliExe;
    waspProjectDir: WaspProjectDir;
  },
): Promise<void> {
  const railwayCli = createCommandWithCwd(
    options.railwayExe,
    options.waspProjectDir,
  );
  await railwayCli([
    "variable",
    "set",
    `${name}=${value}`,
    "--service",
    serviceName,
    "--skip-deploys",
  ]);
}
