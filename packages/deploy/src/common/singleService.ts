import { Command, Option } from "commander";

export const singleServiceGuideUrl =
  "https://wasp.sh/docs/0.27/migration-guide#one-service";

/**
 * Wasp used to deploy the client and the server as two separate services. We
 * don't change these deployments, because moving them needs manual steps.
 */
export class TwoServicesLayoutError extends Error {
  constructor(reason: string) {
    super(
      [
        "This app was deployed as two services, one for the client and one for the server.",
        reason,
        "Wasp now deploys the whole app as one service. Nothing was changed.",
        `Follow this guide to move your app, it keeps your database: ${singleServiceGuideUrl}`,
      ].join("\n"),
    );
  }
}

/**
 * Options that only made sense when the client and the server were separate
 * services. They stop the command, so nobody deploys something different from
 * what they asked for.
 */
export function addTwoServicesOptions(command: Command): void {
  const explanations: Record<string, string> = {
    "--skip-client": "The client and the server are now deployed together.",
    "--skip-server": "The client and the server are now deployed together.",
    "--custom-server-url <url>":
      "The client and the server now have the same address. To use your own domain, set WASP_WEB_CLIENT_URL and WASP_SERVER_URL on the app.",
    "--client-secret <clientSecret>":
      "The client no longer has a service of its own. To set client env vars, set them in the environment of this command (e.g. `REACT_APP_FOO=bar wasp deploy ...`).",
  };

  for (const [flags, explanation] of Object.entries(explanations)) {
    const option = new Option(flags).hideHelp();
    command.addOption(option);
    command.on(`option:${option.name()}`, () => {
      command.error(
        `error: option '${option.long}' is no longer supported. ${explanation}\nLearn more: ${singleServiceGuideUrl}`,
      );
    });
  }
}
