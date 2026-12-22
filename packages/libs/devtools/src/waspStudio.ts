import type { Plugin } from "vite";
import { createWaspCommandLauncher } from "./waspCommandLauncher";

export function waspStudioDevTool(): Plugin {
  return createWaspCommandLauncher({
    id: "wasp-studio",
    title: "Wasp Studio",
    icon: "ph:graph-duotone",
    description: "See how the parts of your app connect.",
    command: ["studio"],
    startTimeoutMs: 60_000,
  });
}
