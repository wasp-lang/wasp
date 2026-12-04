import fs from "node:fs/promises";
import { fileURLToPath } from "node:url";
import type { VirtualFileDefinition } from "@wasp/lib-sdk-core/node/vite";

type VirtualFileSource = Omit<VirtualFileDefinition, "id">;

export function getClientEntryTsxFile(): VirtualFileSource {
  return getFileFromRelativePath("./files/client-entry.tsx");
}

export function getRoutesTsxFile(): VirtualFileSource {
  return getFileFromRelativePath("./files/routes.tsx");
}

export function getSsrEntryTsxFile(): VirtualFileSource {
  return getFileFromRelativePath("./files/ssr-entry.tsx");
}

function getFileFromRelativePath(relativePath: string): VirtualFileSource {
  const path = fileURLToPath(new URL(relativePath, import.meta.url));
  return {
    path,
    getContent: () => fs.readFile(path, "utf-8"),
  };
}
