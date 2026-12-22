import FumadocsLink from "fumadocs-core/link";
import type { ComponentProps } from "react";

type Props = ComponentProps<"a"> & { to?: string };

export default function Link({ to, href, ...props }: Props) {
  const url = to ?? href;
  return <FumadocsLink href={url && stripPathnameProtocol(url)} {...props} />;
}

// Docusaurus uses `pathname://` for links to static files.
function stripPathnameProtocol(url: string): string {
  return url.replace("pathname://", "");
}
