import type { Branded } from "@wasp/lib-sdk-core";

export type UserId = Branded<string, "UserId">;
export type ConnectionId = Branded<string, "ConnectionId">;
export type ClientId = Branded<string, "ClientId">;

export function asUserId(id: string): UserId {
  return id as UserId;
}

export function asConnectionId(id: string): ConnectionId {
  return id as ConnectionId;
}

export function asClientId(id: string): ClientId {
  return id as ClientId;
}
