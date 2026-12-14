// An McpStore backed by the McpConnection
// model Wasp adds to the app's Prisma schema (waspc's DbGenerator.Mcp).
//
// The models work on every database Wasp supports: lists and JSON are stored
// as text, because Prisma has no scalar lists or JSON columns on SQLite.
import type { ConnectionStore, McpStore } from "./store";

/** A Prisma model delegate. The generated client's types differ per app, so they're loose here. */
export type McpPrismaDelegate = {
  findUnique(args: unknown): Promise<any>;
  findFirst(args: unknown): Promise<any>;
  findMany(args: unknown): Promise<any[]>;
  create(args: unknown): Promise<any>;
  update(args: unknown): Promise<any>;
  updateMany(args: unknown): Promise<{ count: number }>;
};

/** The app's Prisma client: only the MCP models are used. */
export type McpPrismaClient = {
  mcpConnection: McpPrismaDelegate;
};

export type McpPrismaStoreOptions = {
  /**
   * Turns the lib's string user IDs into the type of `User.id`. Defaults to
   * leaving them as strings; pass `Number` for `Int` IDs.
   */
  userIdToDb?: (userId: string) => unknown;
};

const toList = (value: string): string[] => JSON.parse(value);
const fromList = (values: string[]): string => JSON.stringify(values);

const connectionFromRow = (row: any) =>
  row && {
    ...row,
    userId: String(row.userId),
    scopes: toList(row.scopes),
    requestedScopes: toList(row.requestedScopes),
  };

/** Prisma's error for a unique constraint violation. */
const isUniqueViolation = (e: unknown) =>
  typeof e === "object" &&
  e !== null &&
  (e as { code?: unknown }).code === "P2002";

export function createPrismaStore(
  prisma: McpPrismaClient,
  options: McpPrismaStoreOptions = {},
): McpStore {
  const connection = prisma.mcpConnection;
  const userIdToDb = options.userIdToDb ?? ((id: string) => id);

  const connections: ConnectionStore = {
    async getConnection(id) {
      return connectionFromRow(await connection.findUnique({ where: { id } }));
    },
    async findActiveConnection(userId, clientId) {
      return connectionFromRow(
        await connection.findFirst({
          where: { userId: userIdToDb(userId), clientId, revokedAt: null },
          orderBy: { createdAt: "desc" },
        }),
      );
    },
    async listActiveConnections(userId) {
      const rows = await connection.findMany({
        where: { userId: userIdToDb(userId), revokedAt: null },
        orderBy: { createdAt: "desc" },
      });
      return rows.map(connectionFromRow);
    },
    async createConnection(record) {
      try {
        return connectionFromRow(
          await connection.create({
            data: {
              ...record,
              userId: userIdToDb(record.userId),
              scopes: fromList(record.scopes),
              requestedScopes: fromList(record.requestedScopes),
            },
          }),
        );
      } catch (e) {
        if (isUniqueViolation(e)) return null;
        throw e;
      }
    },
    async updateConnection(id, patch) {
      const { scopes, requestedScopes, ...rest } = patch;
      await connection.update({
        where: { id },
        data: {
          ...rest,
          ...(scopes && { scopes: fromList(scopes) }),
          ...(requestedScopes && {
            requestedScopes: fromList(requestedScopes),
          }),
        },
      });
    },
    async advanceGeneration(id, from) {
      const { count } = await connection.updateMany({
        where: { id, refreshGeneration: from, revokedAt: null },
        data: { refreshGeneration: from + 1 },
      });
      return count === 1;
    },
    async revokeConnection(id, now) {
      await connection.updateMany({
        where: { id, revokedAt: null },
        data: { revokedAt: now },
      });
    },
  };

  return { connections };
}
