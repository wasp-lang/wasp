import { HttpError, isNonEmpty, type NonEmptyArray } from "@wasp/lib-sdk-core";
import type { ConnectionSummary } from "../../connections";
import { capScopes, normalizeScopes, type ScopeOption } from "../../scopes";
import type { ClientId, UserId } from "../ids";
import type { McpRuntimeBase } from "../runtime";
import type { ActiveConnectionRecord, ConnectionPatch } from "../store";
import { extractClientHost } from "./cimd";

export async function listConnections(
  runtime: McpRuntimeBase,
  userId: UserId,
): Promise<ConnectionSummary[]> {
  const activeConnections =
    await runtime.connections.listActiveConnections(userId);
  return groupConnectionsByClient(activeConnections).map((group) =>
    createConnectionSummary(runtime, group),
  );
}

export async function updateConnection(
  runtime: McpRuntimeBase,
  userId: UserId,
  input: {
    clientId: ClientId;
    scopes?: string[];
    requireConfirmation?: boolean;
  },
): Promise<ConnectionSummary> {
  const [firstConnection, ...restConnections] = await findClientConnections(
    runtime,
    userId,
    input.clientId,
  );
  const applyUpdate = async (
    connection: ActiveConnectionRecord,
  ): Promise<ActiveConnectionRecord> => {
    const patch = createConnectionPatch(runtime, connection, input);
    await runtime.connections.updateConnection(connection.id, patch);
    return { ...connection, ...patch };
  };
  const updatedConnections: NonEmptyArray<ActiveConnectionRecord> = [
    await applyUpdate(firstConnection),
    ...(await Promise.all(restConnections.map(applyUpdate))),
  ];
  return createConnectionSummary(runtime, updatedConnections);
}

export async function revokeConnection(
  runtime: McpRuntimeBase,
  userId: UserId,
  input: { clientId: ClientId },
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

// Only send fields that changed so concurrent updates to another field aren't overwritten.
function createConnectionPatch(
  runtime: McpRuntimeBase,
  connection: ActiveConnectionRecord,
  input: { scopes?: string[]; requireConfirmation?: boolean },
): ConnectionPatch {
  const patch: ConnectionPatch = {};
  if (input.scopes) {
    patch.scopes = capScopes(
      runtime.scopes,
      input.scopes,
      connection.requestedScopes,
    );
    patch.requestedScopes = connection.requestedScopes;
  }
  if (input.requireConfirmation !== undefined) {
    patch.requireConfirmation = input.requireConfirmation;
  }
  return patch;
}

async function findClientConnections(
  runtime: McpRuntimeBase,
  userId: UserId,
  clientId: ClientId,
): Promise<NonEmptyArray<ActiveConnectionRecord>> {
  const activeConnections =
    await runtime.connections.listActiveConnections(userId);
  const matching = activeConnections.filter(
    (connection) => connection.clientId === clientId,
  );
  if (!isNonEmpty(matching)) {
    throw new HttpError(404, "Connected agent not found.");
  }
  return matching;
}

function groupConnectionsByClient(
  connections: ActiveConnectionRecord[],
): NonEmptyArray<ActiveConnectionRecord>[] {
  const groups = new Map<string, NonEmptyArray<ActiveConnectionRecord>>();
  for (const connection of connections) {
    const existing = groups.get(connection.clientId);
    if (existing) {
      existing.push(connection);
    } else {
      groups.set(connection.clientId, [connection]);
    }
  }
  return [...groups.values()];
}

function createConnectionSummary(
  runtime: McpRuntimeBase,
  connections: NonEmptyArray<ActiveConnectionRecord>,
): ConnectionSummary {
  const newest = connections[0];
  const oldest = connections[connections.length - 1] ?? newest;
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
    createdAt: oldest.createdAt.toISOString(),
    lastUsedAt:
      findLatestDate(
        connections.map((connection) => connection.lastUsedAt),
      )?.toISOString() ?? null,
  };
}

function findLatestDate(dates: (Date | null)[]): Date | null {
  return dates.reduce<Date | null>((latest, candidate) => {
    if (!candidate) {
      return latest;
    }
    const isLater = !latest || candidate > latest;
    return isLater ? candidate : latest;
  }, null);
}
