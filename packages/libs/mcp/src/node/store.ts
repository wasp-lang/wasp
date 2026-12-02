// What the MCP server persists: only state that can't be stateless (§5.3).
// Codes and tokens are sealed and never stored (crypto.ts), and client
// metadata documents are cached in memory. A Wasp app backs this with the
// models Wasp adds to its Prisma schema (see prismaStore.ts); tests use the
// in-memory store.

/**
 * One authorization a user gave a client. A client installed twice (say on
 * two machines), or authorized again for more scopes, has one per
 * authorization.
 */
export type ConnectionRecord = {
  id: string;
  userId: string;
  /** The client's CIMD URL. */
  clientId: string;
  clientName: string;
  scopes: string[];
  /** What the client asked for. */
  requestedScopes: string[];
  /**
   * Bumped each time a code is exchanged or a refresh token is used. Codes
   * and refresh tokens carry the generation they expect, so each works once.
   */
  refreshGeneration: number;
  createdAt: Date;
  revokedAt: Date | null;
};

export interface ConnectionStore {
  getConnection(id: string): Promise<ConnectionRecord | null>;
  /** The newest unrevoked connection from this user to this client. */
  findActiveConnection(
    userId: string,
    clientId: string,
  ): Promise<ConnectionRecord | null>;
  /**
   * Null if a connection with this id already exists: the id comes from the
   * authorization code, so that means the code was used twice.
   */
  createConnection(
    record: Omit<ConnectionRecord, "revokedAt" | "refreshGeneration">,
  ): Promise<ConnectionRecord | null>;
  /**
   * Moves `refreshGeneration` from `from` to `from + 1` if it's still `from`
   * and the connection isn't revoked. False otherwise: a code or refresh token
   * was used twice.
   */
  advanceGeneration(id: string, from: number): Promise<boolean>;
  /** Every code and token issued for it stops working on its next use. */
  revokeConnection(id: string, now: Date): Promise<void>;
}

export type McpStore = {
  connections: ConnectionStore;
};
