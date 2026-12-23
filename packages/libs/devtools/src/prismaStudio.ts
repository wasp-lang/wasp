import type { Plugin } from "vite";
import { createWaspCommandLauncher } from "./waspCommandLauncher";

export function prismaStudioDevTool(): Plugin {
  return createWaspCommandLauncher({
    id: "wasp-prisma-studio",
    title: "Prisma Studio",
    icon: "simple-icons:prisma",
    description: "Browse and edit the data in your database.",
    command: (port) => ["db", "studio", "--port", String(port)],
    // Generous, because `wasp db studio` compiles the app and connects to the
    // database before it starts Prisma Studio.
    startTimeoutMs: 60_000,
    requestTimeoutMs: 5_000,
    pollIntervalMs: 250,
    env: {
      // Prisma Studio would otherwise open its own browser tab.
      BROWSER: "none",
    },
  });
}
