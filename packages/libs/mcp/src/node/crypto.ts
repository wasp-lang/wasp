import { EncryptJWT, jwtDecrypt, type JWTPayload } from "jose";
import { createHash, hkdfSync } from "node:crypto";
import { SECOND_MS } from "./time";

export type TokenKind = "access" | "refresh" | "code";

export type TokenCipher = {
  encryptToken: (
    kind: TokenKind,
    payload: JWTPayload,
    expiresAtMs: number,
  ) => Promise<string>;
  decryptToken: <Payload extends JWTPayload>(
    kind: TokenKind,
    token: string,
    now: Date,
  ) => Promise<Payload | null>;
};

export function createTokenCipher(secret: string): TokenCipher {
  const tokenPrefixes: Record<TokenKind, string> = {
    access: "mcp_at_",
    refresh: "mcp_rt_",
    code: "mcp_code_",
  };

  // Derive a separate 256-bit key per token kind so tokens cannot be replayed across kinds.
  const keys: Record<TokenKind, Uint8Array> = {
    access: deriveKey(secret, "access token"),
    refresh: deriveKey(secret, "refresh token"),
    code: deriveKey(secret, "authorization code"),
  };

  return {
    async encryptToken(kind, payload, expiresAtMs) {
      const jwe = await new EncryptJWT(payload)
        .setProtectedHeader({ alg: "dir", enc: "A256GCM" })
        .setExpirationTime(Math.floor(expiresAtMs / SECOND_MS))
        .encrypt(keys[kind]);
      return tokenPrefixes[kind] + jwe;
    },

    async decryptToken<Payload extends JWTPayload>(
      kind: TokenKind,
      token: string,
      now: Date,
    ): Promise<Payload | null> {
      const prefix = tokenPrefixes[kind];
      if (!token.startsWith(prefix)) {
        return null;
      }
      try {
        const { payload } = await jwtDecrypt<Payload>(
          token.slice(prefix.length),
          keys[kind],
          { currentDate: now },
        );
        return payload;
      } catch {
        return null;
      }
    },
  };
}

export function createPkceChallenge(verifier: string): string {
  return createHash("sha256").update(verifier).digest("base64url");
}

export function hashSha256Hex(value: string): string {
  return createHash("sha256").update(value).digest("hex");
}

/** Serializes JSON with object keys sorted so equivalent objects produce identical hashes. */
export function serializeCanonicalJson(value: unknown): string {
  if (Array.isArray(value)) {
    return `[${value.map((item) => (item === undefined ? "null" : serializeCanonicalJson(item))).join(",")}]`;
  }
  if (value !== null && typeof value === "object") {
    const entries = Object.entries(value)
      .filter(([, entryValue]) => entryValue !== undefined)
      .sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0))
      .map(
        ([key, entryValue]) =>
          `${JSON.stringify(key)}:${serializeCanonicalJson(entryValue)}`,
      );
    return `{${entries.join(",")}}`;
  }
  return JSON.stringify(value);
}

export function deriveRequestStateKey(secret: string): string {
  return Buffer.from(deriveKey(secret, "request state")).toString("base64url");
}

function deriveKey(secret: string, purpose: string): Uint8Array {
  return new Uint8Array(
    hkdfSync("sha256", secret, "wasp-mcp", `wasp-mcp ${purpose}`, 32),
  );
}
