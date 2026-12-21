import { useLocation } from "@docusaurus/router";
import type { WrapperProps } from "@docusaurus/types";
import WaspV1Strip from "@site/src/components/WaspV1Strip";
import AnnouncementBar from "@theme-original/AnnouncementBar";
import type AnnouncementBarType from "@theme/AnnouncementBar";
import { type ReactNode } from "react";

type Props = WrapperProps<typeof AnnouncementBarType>;

// Docusaurus renders the announcement bar first in its layout, above the
// navbar, so the Wasp 1.0 strip goes right before it. The landing page has
// its own layout and shows the strip in `components/Nav`.
//
// The announcement bar itself (the swag survey) shows on the docs only.
export default function AnnouncementBarWrapper(props: Props): ReactNode {
  const { pathname } = useLocation();
  const isDocsPage = pathname === "/docs" || pathname.startsWith("/docs/");

  return (
    <>
      {/* The padding lines the strip up with the navbar logo. */}
      <WaspV1Strip innerClassName="px-[var(--ifm-navbar-padding-horizontal)]" />
      {isDocsPage && <AnnouncementBar {...props} />}
    </>
  );
}
