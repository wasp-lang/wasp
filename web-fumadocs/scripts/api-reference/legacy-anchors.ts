import * as fs from "node:fs";

/**
 * Maps the anchors of a Docusaurus API page to the names that they document,
 * e.g. `auth-2` to `App.auth`.
 */
export function readLegacyAnchors(filePath: string): Map<string, string> {
  const names = new Map<string, string>();
  let symbolName = "";
  for (const line of fs.readFileSync(filePath, "utf8").split("\n")) {
    const symbol = line.match(/^### (.+?) \{#(.+)\}$/);
    if (symbol) {
      symbolName = symbol[1].replace(/^\\?<|\\?>$|\(\)$|\\/g, "");
      names.set(symbol[2], symbolName);
      continue;
    }
    const member = line.match(/^#{4,} (.+?)\??(?:\(\))? \{#(.+)\}$/);
    if (member) {
      names.set(member[2], `${symbolName}.${member[1]}`);
    }
    for (const [, anchor, name] of line.matchAll(
      /<a id="([^"]+)"><\/a> `([^`?]+)\??`/g,
    )) {
      names.set(anchor, `${symbolName}.${name}`);
    }
  }
  return names;
}
