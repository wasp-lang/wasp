import { describe, expect, it } from "vitest";
import { assertContainsWaspCommand, assertNonEmptyCode } from "./command";

describe("assertContainsWaspCommand", () => {
  it.each([
    "wasp",
    "wasp --help",
    "wasp dev",
    "wasp db migrate-dev --name init",
    "DATABASE_URL=postgresql://localhost:5432/app wasp db studio",
    "A=1 B=2 wasp dev",
    "npm install\nwasp dev",
    "npm install\n  wasp dev",
    "cd app && wasp dev",
    "npm install; wasp dev",
    "(cd app; wasp build)",
    'NAME="My app" wasp dev',
    "NAME='My app' wasp dev",
  ])("accepts %j", (code) => {
    expect(() => assertContainsWaspCommand(code)).not.toThrow();
  });

  it.each([
    "npm install",
    "waspc dev",
    "wasp-app-runner dev",
    "npm install -g wasp",
    "cd wasp && npm install",
    "npx netlify-cli deploy --filter wasp --no-build",
    "cd .wasp/out",
  ])("rejects %j, which doesn't run wasp", (code) => {
    expect(() => assertContainsWaspCommand(code)).toThrow(
      "Code doesn't contain a `wasp` command",
    );
  });

  it("rejects missing code", () => {
    expect(() => assertContainsWaspCommand(undefined)).toThrow("Code is empty");
  });
});

describe("assertNonEmptyCode", () => {
  it("accepts code", () => {
    expect(() => assertNonEmptyCode("npm install")).not.toThrow();
  });

  it.each([undefined, "", "   ", "\n"])("rejects missing code (%j)", (code) => {
    expect(() => assertNonEmptyCode(code)).toThrow("Code is empty");
  });
});
