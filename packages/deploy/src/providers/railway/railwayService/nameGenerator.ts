import {
  DbServiceName,
  RailwayProjectName,
  ServerServiceName,
} from "../brandedTypes.js";

// The suffix is from when the client was a separate service. We kept it so
// apps from back then keep their address, variables and database.
export const serverServiceNameSuffix = "-server";

export function createRailwayServerServiceName(
  projectName: RailwayProjectName,
): ServerServiceName {
  return `${projectName}${serverServiceNameSuffix}` as ServerServiceName;
}

export function createRailwayDbServiceName(): DbServiceName {
  // Kept as "Postgres" for compatibility with databases created by earlier
  // Wasp versions.
  return "Postgres" as DbServiceName;
}
