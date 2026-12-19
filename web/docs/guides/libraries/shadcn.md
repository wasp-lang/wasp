---
title: "Shadcn in a Wasp app: Vite setup and components"
sidebar_label: Shadcn
description: "Set up Shadcn in a Wasp project: add Tailwind CSS, set up the @ alias, run shadcn init, then add components."
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Shadcn

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.27", Shadcn: new Date("2026-12-16") }} />

## Setting up Shadcn in a Wasp project

We'll be loosely following [the Vite instructions for Shadcn](https://ui.shadcn.com/docs/installation/vite) since Wasp is using Vite + React. Some of the steps don't apply, so we've adjusted them accordingly.

### 1. Add Tailwind CSS

If you haven't added Tailwind CSS to your Wasp project yet, follow the instructions in the [Tailwind CSS guide](./tailwind.md) first.

### 2. Set up the `@` alias

Shadcn components import each other through the `@` alias (e.g. `@/components/ui/button`).

Add the alias to the `paths` in your `tsconfig.src.json`, together with the `wasp/*` entry that Wasp needs:

```diff title="tsconfig.src.json"
 {
   "extends": "@wasp/wasp/tsconfig.paths.json",
   "compilerOptions": {
+    "paths": {
+      "@/*": ["./src/*"],
+      "wasp/*": ["./.wasp/out/sdk/wasp/dist/*"]
+    },
     // ...
   }
 }
```

TypeScript doesn't merge `paths` with the ones of the extended tsconfig, so yours replace Wasp's. That's why they have to repeat the `wasp/*` entry.

The Shadcn CLI only reads `tsconfig.json`, so add the alias there too:

```diff title="tsconfig.json"
 {
+  "compilerOptions": {
+    "paths": {
+      "@/*": ["./src/*"]
+    }
+  },
   "files": [],
   "references": [
     { "path": "./tsconfig.src.json" },
     { "path": "./tsconfig.wasp.json" }
   ],
 }
```

### 3. Set up Shadcn

Go into your project directory and run:

<PackageManagerCommand npm="npx shadcn@latest init -b radix -p luma" />

This initializes Shadcn with the Radix component library and the Luma preset. You should see output like this:

```bash
✔ Preflight checks.
✔ Verifying framework. Found Vite.
✔ Validating Tailwind CSS. Found v4.
✔ Validating import alias.
✔ Writing components.json.
✔ Checking registry.
✔ Installing dependencies.
✔ Updating src/Main.css
✔ Created 1 file:
- src/lib/utils.ts
```

## Adding a component

In this example, we'll add the `Button` component.

### 1. Use the `shadcn` CLI to add the component

We'll add a button component with:

<PackageManagerCommand npm="npx shadcn@latest add button" />

You now have a brand new `button.tsx` file in `src/components/ui`.

### 2. Use the `Button` component

That's it, now you are ready to use the `Button` component!

```tsx title="src/MainPage.tsx"
import "./Main.css";

import { Button } from "@/components/ui/button";

export const MainPage = () => {
  return (
    <div className="container">
      <Button>This works</Button>
    </div>
  );
};
```
