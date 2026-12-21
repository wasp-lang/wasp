import fs from "node:fs";
import path from "node:path";
import { afterEach, beforeEach, describe, expect, test, vi } from "vitest";
import { FakeClis, setupFakeClis } from "../../fakeClis/setupFakeClis.js";

const newLayout = { WASP_DEPLOY_LAYOUT: "one-service" };

beforeEach(() => {
  vi.spyOn(console, "log").mockImplementation(() => {});
  vi.spyOn(process.stderr, "write").mockReturnValue(true);
});

afterEach(() => {
  vi.unstubAllEnvs();
  vi.restoreAllMocks();
});

describe("wasp deploy railway", () => {
  test("setup creates one service, with both URLs under the client's base directory", async () => {
    const clis = setupFakeClis(
      { railway: makeRailway({ services: ["Postgres"] }) },
      { clientBaseDir: "/my-app" },
    );

    await runRailway(clis, ["setup", "test", "--server-secret", "FOO=bar"]);

    const appUrl = "https://${{RAILWAY_PUBLIC_DOMAIN}}/my-app";
    expect(getRailwayCalls(clis, "add")).toEqual([
      [
        "add",
        ...["--service", "test-server"],
        ...["--variables", "WASP_DEPLOY_LAYOUT=one-service"],
        ...["--variables", "PORT=8080"],
        ...["--variables", expect.stringMatching(/^JWT_SECRET=/)],
        ...["--variables", expect.stringMatching(/^MCP_SECRET=/)],
        ...["--variables", `WASP_SERVER_URL=${appUrl}`],
        ...["--variables", `WASP_WEB_CLIENT_URL=${appUrl}`],
        ...["--variables", 'DATABASE_URL=${{"Postgres".DATABASE_URL}}'],
        ...["--variables", "FOO=bar"],
      ],
    ]);
    expect(getRailwayCalls(clis, "domain")).toEqual([
      ["domain", "--service", "test-server", "--port", "8080", "--json"],
    ]);
  });

  test("deploy stores the client env vars on the service and deploys it", async () => {
    const clis = setupFakeClis(
      {
        railway: makeRailway({
          services: ["Postgres", "test-server", "test-client"],
          variables: newLayout,
        }),
      },
      { clientBaseDir: "/my-app" },
    );
    vi.stubEnv("REACT_APP_FOO", "bar");
    vi.stubEnv("REACT_APP_BAZ", "1");
    vi.stubEnv("JWT_SECRET", "secret");

    await runRailway(clis, ["deploy", "test"]);

    const deploymentDir = path.join(clis.waspProjectDir, ".wasp", "out");
    expect(getRailwayCalls(clis, "variable").at(-1)).toEqual([
      ...["variable", "set"],
      "WASP_CLIENT_ENV=REACT_APP_FOO='bar'\nREACT_APP_BAZ='1'",
      ...["--service", "test-server", "--skip-deploys"],
    ]);
    expect(getRailwayCalls(clis, "up")).toEqual([
      [
        ...["up", deploymentDir, "--service", "test-server"],
        ...["--no-gitignore", "--path-as-root", "--ci"],
      ],
    ]);
    expect(
      JSON.parse(
        fs.readFileSync(path.join(deploymentDir, "railway.json"), "utf8"),
      ),
    ).toEqual({
      $schema: "https://railway.com/railway.schema.json",
      build: { builder: "DOCKERFILE" },
      deploy: { healthcheckPath: "/my-app/api/up", drainingSeconds: 30 },
    });
  });

  test("deploy keeps the client env vars on the service if there are no new ones", async () => {
    const clis = setupFakeClis({
      railway: makeRailway({ services: ["test-server"], variables: newLayout }),
    });

    await runRailway(clis, ["deploy", "test"]);

    expect(getRailwayCalls(clis, "variable")).toEqual([
      ["variable", "list", "--service", "test-server", "--json"],
    ]);
    expect(getRailwayCalls(clis, "up")).toHaveLength(1);
  });

  test("deploy fails if the app isn't set up", async () => {
    const clis = setupFakeClis({
      railway: makeRailway({ services: ["Postgres"] }),
    });

    await expect(runRailway(clis, ["deploy", "test"])).rejects.toThrow(
      /"test-server" does not exist.*railway setup/,
    );
  });

  test.each(["setup", "deploy", "launch"])(
    "%s refuses apps deployed as two services before doing anything",
    async (command) => {
      for (const variables of [{}, { WASP_DEPLOY_LAYOUT: "something-else" }]) {
        const clis = setupFakeClis({
          railway: makeRailway({
            services: ["test-server", "test-client"],
            variables,
          }),
        });

        await expect(runRailway(clis, [command, "test"])).rejects.toThrow(
          /two services[^]*Nothing was changed[^]*migration-guide#one-service/,
        );
        expect(clis.getCalls().map(([cli, cmd]) => `${cli} ${cmd}`)).toEqual([
          "railway -V",
          "railway whoami",
          "wasp show",
          "railway status",
          "railway variable",
        ]);
      }
    },
  );
});

function makeRailway({
  services,
  variables = {},
}: {
  services: string[];
  variables?: Record<string, string>;
}): string {
  const status = {
    id: "project-id",
    name: "test",
    services: { edges: services.map((name) => ({ node: { id: name, name } })) },
  };
  const serviceList = services.map((name) => ({
    id: name,
    name,
    volumes: [{ mountPath: "/var/lib/postgresql/data" }],
  }));
  return `
    if (args[0] === "-V") return "railway 5.28.0";
    if (args[0] === "status") return ${asPrintedJson(status)};
    if (args[0] === "service") return ${asPrintedJson(serviceList)};
    if (args[0] === "variable" && args[1] === "list") return ${asPrintedJson(variables)};
    if (args[0] === "domain") return ${asPrintedJson({ domain: "https://test.up.railway.app" })};
  `;
}

function asPrintedJson(value: unknown): string {
  return JSON.stringify(JSON.stringify(value));
}

async function runRailway(clis: FakeClis, args: string[]): Promise<void> {
  // The commands can only be created once, and remember that they already built
  // the app.
  vi.resetModules();
  const { createRailwayCommand } = await import(
    "../../../src/providers/railway/index.js"
  );
  await createRailwayCommand().parseAsync(
    [
      ...args,
      ...["--wasp-exe", clis.waspExe],
      ...["--wasp-project-dir", clis.waspProjectDir],
    ],
    { from: "user" },
  );
}

function getRailwayCalls(clis: FakeClis, command: string): string[][] {
  return clis
    .getCalls()
    .filter(([cli, cmd]) => cli === "railway" && cmd === command)
    .map(([, ...args]) => args);
}
