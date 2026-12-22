import { WaspProjectDir } from "../../../common/brandedTypes.js";
import { createCommandWithCwd } from "../../../common/zx.js";
import { RailwayCliExe, ServerServiceName } from "../brandedTypes.js";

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
