import fs from "node:fs";
import path from "node:path";
import { afterEach, beforeEach, describe, expect, test, vi } from "vitest";
import { FakeClis, setupFakeClis } from "../../fakeClis/setupFakeClis.js";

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
        ...["--variables", "PORT=8080"],
        ...["--variables", expect.stringMatching(/^JWT_SECRET=/)],
        ...["--variables", expect.stringMatching(/^MCP_SECRET=/)],
        ...["--variables", `WASP_SERVER_URL=${appUrl}`],
        ...["--variables", `WASP_WEB_CLIENT_URL=${appUrl}`],
        ...["--variables", 'DATABASE_URL=${{"Postgres".DATABASE_URL}}'],
        ...["--variables", "FOO=bar"],
        "--json",
      ],
    ]);
    expect(getRailwayCalls(clis, "domain")).toEqual([
      ["domain", "--service", "test-server", "--port", "8080", "--json"],
    ]);
    expect(getRailwayCalls(clis, "api")).toEqual([
      [
        "api",
        expect.stringContaining("serviceInstanceUpdate("),
        ...["--raw-var", "serviceId=test-server-id"],
        ...["--raw-var", "environmentId=production-id"],
        "--variables",
        JSON.stringify({
          input: { healthcheckPath: "/my-app/up", drainingSeconds: 30 },
        }),
      ],
    ]);
  });

  test("setup doesn't change an app service that already exists", async () => {
    const clis = setupFakeClis({
      railway: makeRailway({ services: ["Postgres", "test-server"] }),
    });

    await runRailway(clis, ["setup", "test"]);

    expect(getRailwayCalls(clis, "add")).toEqual([]);
    expect(getRailwayCalls(clis, "api")).toEqual([]);
  });

  test("deploy stores the client env vars on the service and deploys it", async () => {
    const clis = setupFakeClis(
      {
        railway: makeRailway({
          services: ["Postgres", "test-server", "test-client"],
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
    // The service's settings stay as the user left them in Railway.
    expect(fs.existsSync(path.join(deploymentDir, "railway.json"))).toBe(false);
    expect(getRailwayCalls(clis, "api")).toEqual([]);
  });

  test("deploy keeps the client env vars on the service if there are no new ones", async () => {
    const clis = setupFakeClis({
      railway: makeRailway({ services: ["test-server"] }),
    });

    await runRailway(clis, ["deploy", "test"]);

    expect(getRailwayCalls(clis, "variable")).toEqual([]);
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
});

function makeRailway({ services }: { services: string[] }): string {
  const status = {
    id: "project-id",
    name: "test",
    services: { edges: services.map((name) => ({ node: { id: name, name } })) },
  };
  const environmentList = {
    environments: [{ id: "production-id", name: "production", isLinked: true }],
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
    if (args[0] === "domain") return ${asPrintedJson({ domain: "https://test.up.railway.app" })};
    if (args[0] === "add") return ${asPrintedJson({ id: "test-server-id", name: "test-server" })};
    if (args[0] === "environment") return ${asPrintedJson(environmentList)};
    if (args[0] === "api") return ${asPrintedJson({ data: { serviceInstanceUpdate: true } })};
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
