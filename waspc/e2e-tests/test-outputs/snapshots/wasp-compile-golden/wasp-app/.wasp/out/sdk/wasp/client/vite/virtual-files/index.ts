import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

export function getClientEntryTsxContent(): string {
  return getFileContentFromRelativePath("./files/client-entry.tsx");
}

export function getRoutesTsxContent(): string {
  return getFileContentFromRelativePath("./files/routes.tsx");
}

export function getSsrEntryTsxContent(): string {
  return getFileContentFromRelativePath("./files/ssr-entry.tsx");
}

/**
 * Returns the path of the generated file that a virtual module is loaded
 * from, e.g. `files/routes.tsx` for `/@wasp/routes.tsx`.
 */
export function getVirtualFilePath(virtualFileId: string): string {
  return fileURLToPath(
    new URL(`./files/${path.basename(virtualFileId)}`, import.meta.url)
  );
}

function getFileContentFromRelativePath(relativePath: string): string {
  return fs.readFileSync(
    new URL(relativePath, import.meta.url),
    "utf-8"
  );
}
