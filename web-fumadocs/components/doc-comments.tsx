"use client";

import Giscus from "@giscus/react";
import { useTheme } from "fumadocs-ui/provider/base";

export function DocComments({ docId }: { docId: string }) {
  const { resolvedTheme } = useTheme();

  return (
    <section className="border-t pt-8">
      <Giscus
        repo="wasp-lang/wasp"
        repoId="MDEwOlJlcG9zaXRvcnkyMzcyMjI2MTk="
        category="Comments"
        categoryId="DIC_kwDODiO6284C08jO"
        mapping="specific"
        strict="1"
        term={docId}
        lang="en"
        reactionsEnabled="0"
        inputPosition="top"
        theme={resolvedTheme === "dark" ? "noborder_dark" : "noborder_light"}
        loading="lazy"
      />
    </section>
  );
}
