import type { Branded } from "@wasp/lib-sdk-core";

export type UserId = Branded<string, "UserId">;
export type ConnectionId = Branded<string, "ConnectionId">;
export type ClientId = Branded<string, "ClientId">;

export function makeUserId(id: string): UserId {
  return id as UserId;
}

export function makeConnectionId(id: string): ConnectionId {
  return id as ConnectionId;
}

export function makeClientId(id: string): ClientId {
  return id as ClientId;
}
