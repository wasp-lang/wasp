import type { Request } from "express";
import { describe, expect, test } from "vitest";
import { getOAuthLoginUrlOnMainAddress } from "../src/index.js";

const mainLoginUrl = new URL("https://myapp.com/api/auth/google/login");

describe("getOAuthLoginUrlOnMainAddress", () => {
  test("lets a login on the main address continue", () => {
    expect(visit("/login", { host: "myapp.com" })).toBeUndefined();
  });

  test("moves a login on another address, and keeps its query", () => {
    expect(visit("/login?a=1", { host: "www.myapp.com" })).toBe(
      "https://myapp.com/api/auth/google/login?a=1&wasp-main-address=1",
    );
  });

  test("prefers the address that the proxy reports", () => {
    const headers = {
      host: "10.0.0.1:8080",
      "x-forwarded-host": "myapp.com, proxy.internal",
    };
    expect(visit("/login", headers)).toBeUndefined();
  });

  test("lets it continue if we already moved it", () => {
    const headers = { host: "10.0.0.1:8080" };
    expect(visit("/login?wasp-main-address=1", headers)).toBeUndefined();
  });
});

function visit(
  originalUrl: string,
  headers: Record<string, string>,
): string | undefined {
  const { searchParams } = new URL(originalUrl, mainLoginUrl);
  const req = {
    originalUrl,
    query: Object.fromEntries(searchParams),
    get: (name: string) => headers[name],
  } as unknown as Request;
  return getOAuthLoginUrlOnMainAddress(req, mainLoginUrl)?.toString();
}
