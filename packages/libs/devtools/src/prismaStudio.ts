import type { Plugin } from "vite";
import { createWaspCommandLauncher } from "./waspCommandLauncher";

export function prismaStudioDevTool(): Plugin {
  return createWaspCommandLauncher({
    id: "wasp-prisma-studio",
    title: "Prisma Studio",
    icon: "simple-icons:prisma",
    description: "Browse and edit the data in your database.",
    command: ["db", "studio"],
    env: {
      // Prisma Studio would otherwise open its own browser tab.
      BROWSER: "none",
    },
  });
}
