"use client";

import { FrameworkProvider } from "fumadocs-core/framework";
import { RootProvider } from "fumadocs-ui/provider/base";
import Image from "next/image";
import Link from "next/link";
import { useParams, usePathname, useRouter } from "next/navigation";
import type { ReactNode } from "react";
import { SearchDialog } from "./search-dialog";

export function SiteProvider({ children }: { children: ReactNode }) {
  return (
    <FrameworkProvider
      usePathname={useDecodedPathname}
      useRouter={useRouter}
      useParams={useParams}
      Link={Link}
      Image={Image}
    >
      <RootProvider search={{ SearchDialog }}>{children}</RootProvider>
    </FrameworkProvider>
  );
}

// Next.js encodes the "@" of `/docs/api/@wasp/spec` only when prerendering,
// which would cause a hydration mismatch.
function useDecodedPathname(): string {
  return decodeURIComponent(usePathname());
}
