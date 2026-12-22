import { hashSha256Hex } from "../crypto";
import { makeArgsHash, type ArgsHash } from "../ids";

export function hashArgs(canonicalArgsJson: string): ArgsHash {
  return makeArgsHash(hashSha256Hex(canonicalArgsJson));
}

export function serializeCanonicalJson(value: unknown): string {
  if (Array.isArray(value)) {
    return `[${value.map(serializeArrayItem).join(",")}]`;
  }
  if (value !== null && typeof value === "object") {
    const entries = Object.entries(value)
      .filter(([, entryValue]) => entryValue !== undefined)
      .sort(([keyA], [keyB]) => compareKeys(keyA, keyB))
      .map(
        ([key, entryValue]) =>
          `${JSON.stringify(key)}:${serializeCanonicalJson(entryValue)}`,
      );
    return `{${entries.join(",")}}`;
  }
  return JSON.stringify(value);
}

function serializeArrayItem(item: unknown): string {
  return item === undefined ? "null" : serializeCanonicalJson(item);
}

function compareKeys(a: string, b: string): number {
  if (a < b) {
    return -1;
  }
  if (a > b) {
    return 1;
  }
  return 0;
}
