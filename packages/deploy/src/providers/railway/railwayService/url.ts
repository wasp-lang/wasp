import { WaspProjectDir } from "../../../common/brandedTypes.js";
import { waspInfo } from "../../../common/terminal.js";
import { createCommandWithCwd, tryRunJsonCommand } from "../../../common/zx.js";
import { Port, RailwayCliExe, ServerServiceName } from "../brandedTypes.js";
import { RailwayCliDomainSchema } from "../jsonOutputSchemas.js";

export async function generateServiceUrl(
  serviceName: ServerServiceName,
  port: Port,
  options: {
    railwayExe: RailwayCliExe;
    waspProjectDir: WaspProjectDir;
  },
): Promise<string> {
  const railwayCli = createCommandWithCwd(
    options.railwayExe,
    options.waspProjectDir,
  );
  const result = await tryRunJsonCommand(
    railwayCli,
    ["domain", "--service", serviceName, "--port", port.toString(), "--json"],
    RailwayCliDomainSchema,
  );

  if (result === null) {
    throw new Error(`There was a problem getting a domain for ${serviceName}.`);
  }

  const { domains } = result;
  const domain = domains[0];

  if (domains.length > 1) {
    waspInfo(`Multiple domains detected, using the first one: ${domain}.`);
    waspInfo(
      "If your app uses a different one, make sure its WASP_WEB_CLIENT_URL and WASP_SERVER_URL variables have it.",
    );
  }

  return domain;
}
