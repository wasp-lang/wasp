import { EncryptJWT, jwtDecrypt, type JWTPayload } from "jose";
import { createHash, hkdfSync } from "node:crypto";
import type {
  AccessTokenPayload,
  AuthCodePayload,
  RefreshTokenPayload,
} from "./oauth/token";
import { SECOND_MS } from "./time";

export type TokenPayloadByKind = {
  access: AccessTokenPayload;
  refresh: RefreshTokenPayload;
  code: AuthCodePayload;
};

export type TokenKind = keyof TokenPayloadByKind;

export type TokenCipher = {
  encryptToken: <Kind extends TokenKind>(
    kind: Kind,
    payload: TokenPayloadByKind[Kind],
    expiresAt: Date,
  ) => Promise<string>;
  decryptToken: <Kind extends TokenKind>(
    kind: Kind,
    token: string,
    now: Date,
  ) => Promise<TokenPayloadByKind[Kind] | null>;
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
    async encryptToken(kind, payload, expiresAt) {
      const jwe = await new EncryptJWT(payload as JWTPayload)
        .setProtectedHeader({ alg: "dir", enc: "A256GCM" })
        .setExpirationTime(Math.floor(expiresAt.getTime() / SECOND_MS))
        .encrypt(keys[kind]);
      return tokenPrefixes[kind] + jwe;
    },

    async decryptToken<Kind extends TokenKind>(
      kind: Kind,
      token: string,
      now: Date,
    ): Promise<TokenPayloadByKind[Kind] | null> {
      const prefix = tokenPrefixes[kind];
      if (!token.startsWith(prefix)) {
        return null;
      }
      try {
        const { payload } = await jwtDecrypt(
          token.slice(prefix.length),
          keys[kind],
          { currentDate: now },
        );
        return payload as TokenPayloadByKind[Kind];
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
