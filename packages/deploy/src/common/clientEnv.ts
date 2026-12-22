// The `Dockerfile` that Wasp generates declares this build argument. Keep in
// sync with `Wasp.Generator.DockerGenerator.clientEnvBuildArgName`.
export const clientEnvBuildArgName = "WASP_CLIENT_ENV";

const clientEnvVarPrefix = "REACT_APP_";

/**
 * Client env vars end up in the files browsers download, so the app needs them
 * when its image is built. We take them from the environment of this command,
 * and return them in the format of a `.env` file.
 */
export function getClientEnvAsDotEnv(
  env: NodeJS.ProcessEnv = process.env,
): string | null {
  const clientEnvVars = Object.entries(env).filter(
    ([name, value]) =>
      name.startsWith(clientEnvVarPrefix) && value !== undefined,
  );
  if (clientEnvVars.length === 0) {
    return null;
  }
  return clientEnvVars
    .map(([name, value]) => `${name}=${quoteDotEnvValue(name, value!)}`)
    .join("\n");
}

// `.env` files have no way to escape a quote, so we use one that isn't in the
// value.
function quoteDotEnvValue(name: string, value: string): string {
  const quote = ["'", "`", '"'].find((quote) => !value.includes(quote));
  if (quote === undefined) {
    throw new Error(
      `Can't pass ${name} to the app's build, because its value has all three kinds of quotes: ', " and \`.`,
    );
  }
  return `${quote}${value}${quote}`;
}

// The `Dockerfile` that Wasp generates also declares this build argument. It's
// optional: the prerendered pages show the app's address if it's set.
export const appUrlBuildArgName = "WASP_WEB_CLIENT_URL";
