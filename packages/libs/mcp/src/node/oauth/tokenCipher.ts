import { EncryptJWT, jwtDecrypt, type JWTPayload } from "jose";
import { deriveKey } from "../crypto";
import type { ClientId, ConnectionId, UserId } from "../ids";
import { SECOND_MS } from "../time";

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

export type TokenPayloadByKind = {
  access: AccessTokenPayload;
  refresh: RefreshTokenPayload;
  code: AuthCodePayload;
};

export type TokenKind = keyof TokenPayloadByKind;

export type AuthCodePayload = {
  connectionId: ConnectionId;
  userId: UserId;
  clientId: ClientId;
  clientName: string;
  redirectUri: string;
  codeChallenge: string;
  scopes: string[];
  requestedScopes: string[];
  resource: string;
  requireConfirmation: boolean;
};

export type AccessTokenPayload = {
  connectionId: ConnectionId;
  resource: string;
};

export type RefreshTokenPayload = {
  connectionId: ConnectionId;
  generation: number;
  resource: string;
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
