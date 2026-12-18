import { type ReactNode } from "react";
import { assertContainsWaspCommand } from "./command";
import PackageManagerCommandBlock from "./PackageManagerCommandBlock";

/** Shows Wasp commands as a code block. */
export default function WaspCommandBlock({
  code,
  metastring,
}: {
  /** The commands as you'd run them with the global Wasp CLI, e.g. `wasp dev`. */
  code: string;
  /** The code block meta, e.g. `title="redeploy.sh" showLineNumbers`. */
  metastring?: string;
}): ReactNode {
  assertContainsWaspCommand(code);

  // The code can have package manager lines too, e.g. `npm install`.
  return <PackageManagerCommandBlock code={code} metastring={metastring} />;
}
