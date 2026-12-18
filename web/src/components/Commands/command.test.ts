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
  ])("accepts %j", (code) => {
    expect(() => assertContainsWaspCommand(code)).not.toThrow();
  });

  it.each(["npm install", "waspc dev", "cd app && wasp dev"])(
    "rejects %j, which has no line that starts with wasp",
    (code) => {
      expect(() => assertContainsWaspCommand(code)).toThrow(
        "Code doesn't contain a `wasp` command",
      );
    },
  );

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
