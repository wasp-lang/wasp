import type { Plugin } from "vite";
import { createWaspCommandLauncher } from "./waspCommandLauncher";

export function waspStudioDevTool(): Plugin {
  return createWaspCommandLauncher({
    id: "wasp-studio",
    title: "Wasp Studio",
    icon: "ph:graph-duotone",
    description: "See how the parts of your app connect.",
    command: (port) => ["studio", "--port", String(port)],
    // Generous, because `wasp studio` analyzes the app before it starts the
    // server.
    startTimeoutMs: 60_000,
    requestTimeoutMs: 5_000,
    pollIntervalMs: 250,
  });
}
