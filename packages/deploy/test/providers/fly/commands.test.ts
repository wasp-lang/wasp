import fs from "node:fs";
import path from "node:path";
import { afterEach, beforeEach, describe, expect, test, vi } from "vitest";
import { FakeClis, setupFakeClis } from "../../fakeClis/setupFakeClis.js";

const flyctl = `
  if (args[0] === "version") return "flyctl v0.5.0 linux/amd64";
  if (args[0] === "platform") return JSON.stringify([{ code: "ams", name: "Amsterdam" }]);
  if (args[0] === "secrets" && args[1] === "list") return JSON.stringify([{ name: "DATABASE_URL" }]);
  if (args[0] === "launch") {
    fs.writeFileSync("fly.toml", [
      "# fly.toml app configuration file",
      "app = '" + args[args.indexOf("--name") + 1] + "'",
      "primary_region = 'ams'",
      "",
      "[http_service]",
      "  internal_port = 3000",
      "  min_machines_running = 0",
      "",
    ].join("\\n"));
  }
`;

const cwd = process.cwd();

beforeEach(() => {
  vi.spyOn(console, "log").mockImplementation(() => {});
  vi.spyOn(process.stderr, "write").mockReturnValue(true);
});

afterEach(() => {
  process.chdir(cwd);
  vi.unstubAllEnvs();
  vi.restoreAllMocks();
});

describe("wasp deploy fly", () => {
  test("setup creates one app, with both URLs under the client's base directory", async () => {
    const clis = setupFakeClis({ flyctl }, { clientBaseDir: "/my-app/" });

    await runFly(clis, ["setup", "test", "ams", "--server-secret", "FOO=bar"]);

    const calls = clis.getCalls();
    expect(calls).toContainEqual([
      "flyctl",
      ...["launch", "--no-deploy"],
      ...["--name", "test-server", "--region", "ams"],
    ]);
    expect(calls).toContainEqual([
      "flyctl",
      ...["secrets", "set"],
      expect.stringMatching(/^JWT_SECRET=/),
      expect.stringMatching(/^MCP_SECRET=/),
      "PORT=8080",
      "WASP_WEB_CLIENT_URL=https://test-server.fly.dev/my-app",
      "WASP_SERVER_URL=https://test-server.fly.dev/my-app",
      "FOO=bar",
    ]);
    expect(
      calls.filter(([cli, cmd]) => cli === "flyctl" && cmd === "launch"),
    ).toHaveLength(1);
    expect(readToml(clis)).toBe(
      [
        "# fly.toml app configuration file",
        "app = 'test-server'",
        "primary_region = 'ams'",
        "kill_timeout = '30s'",
        "",
        "[http_service]",
        "  internal_port = 8080",
        "  min_machines_running = 1",
        "",
      ].join("\n"),
    );
  });

  test("deploy passes the client env vars to the build, and nothing else", async () => {
    const clis = setupFakeClis({ flyctl });
    writeToml(clis, "fly-app.toml");
    vi.stubEnv("REACT_APP_FOO", "it's a value");
    vi.stubEnv("JWT_SECRET", "secret");

    await runFly(clis, ["deploy"]);

    expect(clis.getCalls().at(-2)).toEqual([
      "flyctl",
      ...["deploy", "--remote-only"],
      ...["--build-arg", "WASP_CLIENT_ENV=REACT_APP_FOO=`it's a value`"],
    ]);
  });

  test("deploy fails if the app isn't set up", async () => {
    const clis = setupFakeClis({ flyctl });

    await expect(runFly(clis, ["deploy"])).rejects.toThrow(
      /fly-app\.toml missing.*fly setup/,
    );
    expect(isBuilt(clis)).toBe(false);
  });

  test.each([
    ["setup", "test", "ams"],
    ["launch", "test", "ams"],
    ["create-db", "ams"],
    ["deploy"],
    ["cmd", "status"],
  ])(
    "%s refuses apps deployed as two services before doing anything",
    async (...args) => {
      for (const tomlFileName of ["fly-server.toml", "fly-client.toml"]) {
        const clis = setupFakeClis({ flyctl });
        writeToml(clis, "fly-app.toml");
        writeToml(clis, tomlFileName);

        await expect(runFly(clis, args)).rejects.toThrow(
          /two services[^]*Nothing was changed[^]*migration-guide#one-service/,
        );
        expect(clis.getCalls()).toEqual([]);
      }
    },
  );

  test("looks for apps deployed as two services in the TOML directory", async () => {
    const clis = setupFakeClis({ flyctl });
    const flyTomlDir = path.join(clis.waspProjectDir, "fly");
    fs.mkdirSync(flyTomlDir);
    writeToml(clis, "fly/fly-server.toml");

    await expect(
      runFly(clis, ["deploy", "--fly-toml-dir", flyTomlDir]),
    ).rejects.toThrow("two services");
  });

  test.each([
    ["--skip-client"],
    ["--skip-server"],
    ["--custom-server-url", "https://api.example.com"],
    ["--custom-server-url=https://api.example.com"],
  ])("explains that %s is no longer supported", async (...args) => {
    const clis = setupFakeClis({ flyctl });
    writeToml(clis, "fly-app.toml");
    const exit = mockProcessExit();

    await expect(runFly(clis, ["deploy", ...args])).rejects.toThrow("exit 1");
    expect(exit).toHaveBeenCalledWith(1);
    expect(process.stderr.write).toHaveBeenCalledWith(
      expect.stringContaining("is no longer supported"),
    );
    expect(clis.getCalls()).toEqual([]);
  });

  test("cmd accepts the server context, but not the client's", async () => {
    const clis = setupFakeClis({ flyctl });
    writeToml(clis, "fly-app.toml");
    mockProcessExit();

    await runFly(clis, ["cmd", "status", "--context=server"]);
    expect(clis.getCalls().at(-1)).toEqual(["flyctl", "status"]);

    await expect(
      runFly(clis, ["cmd", "status", "--context=client"]),
    ).rejects.toThrow("exit 1");
  });
});

async function runFly(clis: FakeClis, args: string[]): Promise<void> {
  // The commands can only be created once, and remember that they already built
  // the app.
  vi.resetModules();
  const { createFlyCommand } = await import(
    "../../../src/providers/fly/index.js"
  );
  await createFlyCommand().parseAsync(
    [
      ...args,
      ...["--wasp-exe", clis.waspExe],
      ...["--wasp-project-dir", clis.waspProjectDir],
    ],
    { from: "user" },
  );
}

function mockProcessExit() {
  return vi.spyOn(process, "exit").mockImplementation((code) => {
    throw new Error(`exit ${code}`);
  });
}

function writeToml(clis: FakeClis, fileName: string): void {
  fs.writeFileSync(
    path.join(clis.waspProjectDir, fileName),
    "app = 'test-server'\n",
  );
}

function readToml(clis: FakeClis): string {
  return fs.readFileSync(
    path.join(clis.waspProjectDir, "fly-app.toml"),
    "utf8",
  );
}

function isBuilt(clis: FakeClis): boolean {
  return clis
    .getCalls()
    .some(([cli, cmd]) => cli === "wasp" && cmd === "build");
}
