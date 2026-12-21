import fs from "node:fs";
import path from "node:path";

import { getAppUrl } from "../../common/appUrl.js";

// When a new deployment replaces the app, Railway waits this long before
// killing the old one. The app needs time to finish the requests and jobs in
// progress, and by default Railway gives it none. Keep it longer than
// `Wasp.Generator.DockerGenerator.shutdownTimeoutSeconds`.
const drainingSeconds = 30;

/**
 * Adds the configuration that Railway reads from the directory we deploy.
 * https://docs.railway.com/config-as-code/reference
 */
export function writeRailwayConfig(
  deploymentDir: string,
  clientBaseDir: string,
): void {
  fs.writeFileSync(
    path.join(deploymentDir, "railway.json"),
    JSON.stringify(createRailwayConfig(clientBaseDir), null, 2),
  );
}

// NOTE: When updating this config, make sure to also update it in the Railway
// deployment docs at: web/docs/guides/deployment/cloud-providers/railway.md
export function createRailwayConfig(clientBaseDir: string) {
  return {
    $schema: "https://railway.com/railway.schema.json",
    build: {
      builder: "DOCKERFILE",
    },
    deploy: {
      // The old deployment serves until this path responds.
      healthcheckPath: getAppUrl("", clientBaseDir) + "/api/up",
      drainingSeconds,
    },
  };
}
