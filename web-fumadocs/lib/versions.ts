import versions from "@site/versions.json";
import { SITE_URL } from "./site";

export const [latestVersion, ...olderVersions] = versions;

export function getOldDocsUrl(version: string): string {
  return `${SITE_URL}/docs/${version}`;
}
