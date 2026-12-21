import { WaspProjectDir } from "../../../common/brandedTypes.js";
import { TwoServicesLayoutError } from "../../../common/singleService.js";
import { RailwayCliExe, ServerServiceName } from "../brandedTypes.js";
import { getServiceVariables } from "./variables.js";

// Marks a server service that serves the whole app. Services from when the
// client was a separate service have the same name, but don't have this
// variable. NOTE: The migration guide tells users to set it by hand.
export const layoutVariable = {
  name: "WASP_DEPLOY_LAYOUT",
  value: "one-service",
};

export async function assertServiceHasWholeApp(
  serverServiceName: ServerServiceName,
  options: {
    railwayExe: RailwayCliExe;
    waspProjectDir: WaspProjectDir;
  },
): Promise<void> {
  const variables = await getServiceVariables(serverServiceName, options);
  if (variables[layoutVariable.name] !== layoutVariable.value) {
    throw new TwoServicesLayoutError(
      `The Railway service "${serverServiceName}" doesn't have the variable ${layoutVariable.name}=${layoutVariable.value}.`,
    );
  }
}
