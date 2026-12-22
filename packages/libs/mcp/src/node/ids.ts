import type { Branded } from "@wasp/lib-sdk-core";

export type UserId = Branded<string, "UserId">;
export type ConnectionId = Branded<string, "ConnectionId">;
export type ClientId = Branded<string, "ClientId">;
export type ActionId = Branded<string, "ActionId">;
export type ArgsHash = Branded<string, "ArgsHash">;

export function makeUserId(id: string): UserId {
  return id as UserId;
}

export function makeConnectionId(id: string): ConnectionId {
  return id as ConnectionId;
}

export function makeClientId(id: string): ClientId {
  return id as ClientId;
}

export function makeActionId(id: string): ActionId {
  return id as ActionId;
}

export function makeArgsHash(hash: string): ArgsHash {
  return hash as ArgsHash;
}
