import { Callout } from "fumadocs-ui/components/callout";
import type { ReactNode } from "react";

export default function Admonition({
  children,
}: {
  type: "note";
  children: ReactNode;
}) {
  return <Callout>{children}</Callout>;
}
