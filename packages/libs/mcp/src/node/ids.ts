import type { Branded } from "@wasp/lib-sdk-core";
import { hashSha256Hex } from "./crypto";

export type UserId = Branded<string, "UserId">;
export type ConnectionId = Branded<string, "ConnectionId">;
export type ClientId = Branded<string, "ClientId">;
export type ActionId = Branded<string, "ActionId">;
export type ArgsHash = Branded<string, "ArgsHash">;

export function asUserId(id: string): UserId {
  return id as UserId;
}

export function asConnectionId(id: string): ConnectionId {
  return id as ConnectionId;
}

export function asClientId(id: string): ClientId {
  return id as ClientId;
}

export function asActionId(id: string): ActionId {
  return id as ActionId;
}

export function hashArgs(canonicalArgsJson: string): ArgsHash {
  return hashSha256Hex(canonicalArgsJson) as ArgsHash;
}
