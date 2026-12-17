import { describe, expect, it } from "vitest";
import {
  fromNpmCommand,
  toPackageManagerCommands,
} from "./toPackageManagerCommands";

describe("fromNpmCommand", () => {
  it.each([
    {
      npm: "npm install",
      pnpm: "pnpm install",
      bun: "bun install",
    },
    {
      npm: "npm i -D @types/multer",
      pnpm: "pnpm add --save-dev @types/multer",
      bun: "bun add --dev @types/multer",
    },
    {
      npm: "npm install --save-exact prisma@6.19.3",
      pnpm: "pnpm add --save-exact prisma@6.19.3",
      bun: "bun add --exact prisma@6.19.3",
    },
    {
      npm: "npm install -g @wasp/cli",
      pnpm: "pnpm add --global @wasp/cli",
      bun: "bun add --global @wasp/cli",
    },
    {
      npm: "npm uninstall axios",
      pnpm: "pnpm remove axios",
      bun: "bun remove axios",
    },
    {
      npm: "npm ci",
      pnpm: "pnpm install --frozen-lockfile",
      bun: "bun install --frozen-lockfile",
    },
    {
      npm: "npm run wasp -- db migrate-dev --name init",
      pnpm: "pnpm run wasp db migrate-dev --name init",
      bun: "bun run wasp db migrate-dev --name init",
    },
    {
      npm: "npm test -- --ui",
      pnpm: "pnpm test --ui",
      bun: "bun run test --ui",
    },
    {
      npm: "npx shadcn@latest add button",
      pnpm: "pnpm dlx shadcn@latest add button",
      bun: "bunx shadcn@latest add button",
    },
    {
      npm: "DATABASE_URL=postgres://db npm run wasp -- db studio",
      pnpm: "DATABASE_URL=postgres://db pnpm run wasp db studio",
      bun: "DATABASE_URL=postgres://db bun run wasp db studio",
    },
  ])("writes `$npm` out for pnpm and Bun", (commands) => {
    expect(fromNpmCommand(commands.npm)).toEqual(commands);
  });

  it("keeps the `--` that belongs to the script", () => {
    expect(
      fromNpmCommand("npm run wasp -- deploy fly cmd -- secrets list").pnpm,
    ).toBe("pnpm run wasp deploy fly cmd -- secrets list");
  });

  it("changes only the lines that run npm", () => {
    expect(
      fromNpmCommand("# Installs npm packages.\ncd app\nnpm install").pnpm,
    ).toBe("# Installs npm packages.\ncd app\npnpm install");
  });

  it.each(["npm publish", "npm ci --omit=dev", "cd app && npm ci"])(
    "refuses `%s`, which it can't write out",
    (npmCommand) => {
      expect(() => fromNpmCommand(npmCommand)).toThrow(/Don't know how/);
    },
  );
});

describe("toPackageManagerCommands", () => {
  it("keeps `wasp` commands for the global Wasp CLI", () => {
    expect(toPackageManagerCommands("wasp db migrate-dev", "global")).toEqual({
      npm: "wasp db migrate-dev",
      pnpm: "wasp db migrate-dev",
      bun: "wasp db migrate-dev",
    });
  });

  it.each([
    { wasp: "wasp dev", npm: "npm run dev", pnpm: "pnpm run dev" },
    {
      wasp: "wasp dev --db-port 5433",
      npm: "npm run dev -- --db-port 5433",
      pnpm: "pnpm run dev --db-port 5433",
    },
    { wasp: "wasp build", npm: "npm run build", pnpm: "pnpm run build" },
    {
      wasp: "wasp build start",
      npm: "npm run preview",
      pnpm: "pnpm run preview",
    },
    {
      wasp: "wasp db migrate-dev",
      npm: "npm run wasp -- db migrate-dev",
      pnpm: "pnpm run wasp db migrate-dev",
    },
    {
      wasp: "wasp new my-app",
      npm: "npx @wasp/cli@latest new my-app",
      pnpm: "pnpm dlx @wasp/cli@latest new my-app",
    },
    {
      wasp: "DATABASE_URL=postgres://db wasp db studio",
      npm: "DATABASE_URL=postgres://db npm run wasp -- db studio",
      pnpm: "DATABASE_URL=postgres://db pnpm run wasp db studio",
    },
  ])(
    "runs `$wasp` through the project's scripts for the project's Wasp",
    ({ wasp, npm, pnpm }) => {
      const commands = toPackageManagerCommands(wasp, "project");
      expect(commands.npm).toBe(npm);
      expect(commands.pnpm).toBe(pnpm);
    },
  );

  it("changes the npm lines next to the `wasp` ones for either Wasp CLI", () => {
    expect(
      toPackageManagerCommands("npm install\nwasp dev", "global").bun,
    ).toBe("bun install\nwasp dev");
  });
});
