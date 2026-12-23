import type { NonEmptyArray } from "./types.js";

export function isNotNull<T>(value: T | null): value is T {
  return value !== null;
}

export function isNonEmpty<T>(items: T[]): items is NonEmptyArray<T> {
  return items.length > 0;
}
