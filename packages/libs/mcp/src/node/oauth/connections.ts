import { HttpError } from "@wasp/lib-sdk-core";
import { capScopes, normalizeScopes } from "../../scopes";
import type { ConnectionSummary, ScopeOption } from "../../types";
import type { McpRuntimeBase } from "../runtime";
import type { ConnectionRecord } from "../store";

export async function listConnections(
  runtime: McpRuntimeBase,
  userId: string,
): Promise<ConnectionSummary[]> {
  const activeConnections =
    await runtime.connections.listActiveConnections(userId);
  return groupConnectionsByClient(activeConnections).map((group) =>
    createConnectionSummary(runtime, group),
  );
}

export async function updateConnection(
  runtime: McpRuntimeBase,
  userId: string,
  input: {
    clientId: string;
    scopes?: string[];
    requireConfirmation?: boolean;
  },
): Promise<ConnectionSummary> {
  const connections = await findClientConnections(
    runtime,
    userId,
    input.clientId,
  );
  const updatedConnections = await Promise.all(
    connections.map(async (connection) => {
      // Only send fields that changed so concurrent updates to another field aren't overwritten.
      const patch = {
        ...(input.scopes && {
          scopes: capScopes(
            runtime.scopes,
            input.scopes,
            connection.requestedScopes,
          ),
          requestedScopes: connection.requestedScopes,
        }),
        ...(input.requireConfirmation !== undefined && {
          requireConfirmation: input.requireConfirmation,
        }),
      };
      await runtime.connections.updateConnection(connection.id, patch);
      return { ...connection, ...patch };
    }),
  );
  return createConnectionSummary(runtime, updatedConnections);
}

export async function revokeConnection(
  runtime: McpRuntimeBase,
  userId: string,
  input: { clientId: string },
): Promise<void> {
  const connections = await findClientConnections(
    runtime,
    userId,
    input.clientId,
  );
  const now = runtime.now();
  await Promise.all(
    connections.map((connection) =>
      runtime.connections.revokeConnection(connection.id, now),
    ),
  );
}

export function listScopeOptions(runtime: McpRuntimeBase): ScopeOption[] {
  return Object.entries(runtime.scopes).map(([scope, definition]) => ({
    scope,
    label: definition.label,
    description: definition.description,
    implies: [...(definition.implies ?? [])],
  }));
}

async function findClientConnections(
  runtime: McpRuntimeBase,
  userId: string,
  clientId: string,
): Promise<ConnectionRecord[]> {
  const activeConnections =
    await runtime.connections.listActiveConnections(userId);
  const matching = activeConnections.filter(
    (connection) => connection.clientId === clientId,
  );
  if (matching.length === 0) {
    throw new HttpError(404, "Connected agent not found.");
  }
  return matching;
}

function groupConnectionsByClient(
  connections: ConnectionRecord[],
): ConnectionRecord[][] {
  const groups = new Map<string, ConnectionRecord[]>();
  for (const connection of connections) {
    const existing = groups.get(connection.clientId) ?? [];
    groups.set(connection.clientId, [...existing, connection]);
  }
  return [...groups.values()];
}

function createConnectionSummary(
  runtime: McpRuntimeBase,
  connections: ConnectionRecord[],
): ConnectionSummary {
  const newest = connections[0]!;
  return {
    clientId: newest.clientId,
    clientName: newest.clientName,
    clientHost: extractClientHost(newest.clientId),
    scopes: normalizeScopes(
      runtime.scopes,
      connections.flatMap((connection) => connection.scopes),
    ),
    requestedScopes: normalizeScopes(
      runtime.scopes,
      connections.flatMap((connection) => connection.requestedScopes),
    ),
    requireConfirmation: connections.every(
      (connection) => connection.requireConfirmation,
    ),
    createdAt: connections.at(-1)!.createdAt.toISOString(),
    lastUsedAt:
      findLatestDate(
        connections.map((connection) => connection.lastUsedAt),
      )?.toISOString() ?? null,
  };
}

export function extractClientHost(clientId: string): string {
  try {
    return new URL(clientId).hostname;
  } catch {
    return clientId;
  }
}

function findLatestDate(dates: (Date | null)[]): Date | null {
  return dates.reduce<Date | null>(
    (latest, candidate) =>
      !candidate || (latest && latest >= candidate) ? latest : candidate,
    null,
  );
}
