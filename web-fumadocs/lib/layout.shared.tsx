import type { BaseLayoutProps, LinkItemType } from "fumadocs-ui/layouts/shared";
import { REPO_URL } from "./site";
import { getOldDocsUrl, latestVersion, olderVersions } from "./versions";

export const blogLink: LinkItemType = {
  text: "Blog",
  url: "/blog",
  active: "nested-url",
};

export const docsLinks: LinkItemType[] = [
  { text: "Docs", url: "/docs" },
  { text: "API", url: "/docs/api" },
  { text: "Guides", url: "/docs/guides" },
];

export const versionMenu: LinkItemType = {
  type: "menu",
  text: latestVersion,
  items: olderVersions.map((version) => ({
    text: version,
    url: getOldDocsUrl(version),
    external: true,
  })),
};

export function baseOptions(): BaseLayoutProps {
  return {
    githubUrl: REPO_URL,
    nav: {
      title: (
        <>
          <img src="/img/wasp-logo.svg" alt="" className="size-7 border" />
          <span className="font-mono font-bold">Wasp</span>
        </>
      ),
    },
  };
}
