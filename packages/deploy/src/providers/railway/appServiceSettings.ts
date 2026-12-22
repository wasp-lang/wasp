import { getAppUrl } from "../../common/appUrl.js";

// When a new deployment replaces the app, Railway waits this long before
// killing the old one. The app needs time to finish the requests and jobs in
// progress, and by default Railway gives it none. Keep it longer than
// `Wasp.Generator.DockerGenerator.shutdownTimeoutSeconds`.
const drainingSeconds = 30;

/**
 * The settings Wasp gives the app's service when it creates it. Later deploys
 * don't change them, so users can change them in Railway's dashboard.
 */
// NOTE: When updating these settings, make sure to also update them in the
// Railway deployment docs at: web/docs/guides/deployment/cloud-providers/railway.md
export function getAppServiceSettings(clientBaseDir: string) {
  return {
    // Railway keeps the old deployment serving until this path responds.
    healthcheckPath: getAppUrl("", clientBaseDir) + "/up",
    drainingSeconds,
  };
}
