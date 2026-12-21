import { createHash, hkdfSync } from "node:crypto";

export function createPkceChallenge(verifier: string): string {
  return createHash("sha256").update(verifier).digest("base64url");
}

export function hashSha256Hex(value: string): string {
  return createHash("sha256").update(value).digest("hex");
}

export function deriveRequestStateKey(secret: string): string {
  return Buffer.from(deriveKey(secret, "request state")).toString("base64url");
}

export function deriveKey(secret: string, purpose: string): Uint8Array {
  return new Uint8Array(
    hkdfSync("sha256", secret, "wasp-mcp", `wasp-mcp ${purpose}`, 32),
  );
}
