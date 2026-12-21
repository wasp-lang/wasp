{{={= =}=}}
/**
 * Starts the built app, which is what its Docker image runs.
 */
{=# runsMigrations =}
import { spawnSync } from "node:child_process";
import { fileURLToPath } from "node:url";
{=/ runsMigrations =}
import { networkInterfaces } from "node:os";

const CLIENT_URL_ENV_VAR = "{= clientUrlEnvVarName =}";
const SERVER_URL_ENV_VAR = "{= serverUrlEnvVarName =}";

assertClientAndServerShareAddress();
{=# runsMigrations =}
runMigrations();
{=/ runsMigrations =}
setServerDefaults();
await import(getBuiltFile("index.mjs").href);

// A function, because TypeScript checks this file before the build creates them.
function getBuiltFile(relPath: string): URL {
  return new URL(`../build/server/${relPath}`, import.meta.url);
}

/**
 * We only look at the settings, so we can stop before the migrations change
 * the database.
 */
function assertClientAndServerShareAddress(): void {
  const clientOrigin = getOriginFromEnv(CLIENT_URL_ENV_VAR);
  const serverOrigin = getOriginFromEnv(SERVER_URL_ENV_VAR);

  if (clientOrigin && serverOrigin && clientOrigin !== serverOrigin) {
    console.error(
      `${CLIENT_URL_ENV_VAR} (${clientOrigin}) and ${SERVER_URL_ENV_VAR} (${serverOrigin}) point to different addresses.\n` +
        "The client and the server now run together, on the same address. Set both to the address your users visit.\n" +
        "If you host them separately, read https://wasp.sh/docs/0.27/migration-guide#separate-hosting before you continue.",
    );
    process.exit(1);
  }
}

function setServerDefaults(): void {
  // How many seconds the server waits for the requests and jobs in progress
  // when it stops. Hosts usually give apps more time than that if you ask them.
  process.env.SERVER_SHUTDOWN_TIMEOUT ||= "{= shutdownTimeoutSeconds =}";

  // The server would listen on `HOST`, but some shells and hosts set it to the
  // name of the machine. Users can choose the address with `NITRO_HOST`.
  if (process.env.HOST) {
    process.env.NITRO_HOST ||= hasIpv6() ? "::" : "0.0.0.0";
  }
}

function hasIpv6(): boolean {
  return Object.values(networkInterfaces())
    .flat()
    .some((address) => address?.family === "IPv6");
}

/** The server checks that the values are valid, with better messages. */
function getOriginFromEnv(name: string): string | undefined {
  const url = process.env[name];
  return url && URL.canParse(url) ? new URL(url).origin : undefined;
}
{=# runsMigrations =}

function runMigrations(): void {
  // We run Prisma's file directly because the built app only has the files it
  // needs, without `node_modules/.bin`.
  const prismaCli = getBuiltFile("node_modules/prisma/build/index.js");
  const { status } = spawnSync(
    process.execPath,
    [
      fileURLToPath(prismaCli),
      "migrate",
      "deploy",
      "--schema={= dbSchemaFile =}",
    ],
    { stdio: "inherit" },
  );
  if (status !== 0) {
    process.exit(status ?? 1);
  }
}
{=/ runsMigrations =}
