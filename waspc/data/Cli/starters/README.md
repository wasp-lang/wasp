# Wasp Starters

This directory contains starter templates for creating new Wasp projects.

## How Wasp Starters Work

When you create a new project using `wasp new`, Wasp creates the project in 4 steps:

1. **Copy skeleton files**: Wasp copies the [`skeleton`](./skeleton) files into the project directory
2. **Copy starter template files**: Wasp copies the chosen starter template files (e.g., `basic`) into the project directory
3. **Add package manager files**: Wasp adds the files from [`package-managers`](./package-managers) that belong to the project's package manager. See [Package managers](#package-managers)
4. **Replace placeholders**: Wasp replaces template placeholders in the project files (e.g., app name)

Due to this behavior, all files shared by all starters are placed in the [`skeleton`](./skeleton) directory.

The `basic` starter builds on top of `minimal`: `basic/src/Main.css` is a copy of `minimal/src/Main.css`, which `basic` loads into Tailwind's base layer. Keep both files identical.

## Package managers

The skeleton and the starters work with every package manager. A starter can have several packages, like the `app`, `blog` and `e2e-tests` of Open SaaS. Wasp sets up each dir that has a `package.json`. What differs between package managers is in `package-managers/<name>`:

- The fields of `package.json` there are added to the end of the package's `package.json`. If the starter's own `package.json` already has any of them, it stays as it is.
- Every other file is copied into the package, unless the starter already has it.

`README.md` and `AGENTS.md` name commands through placeholders:

| Placeholder               | npm                | pnpm            |
| ------------------------- | ------------------ | --------------- |
| `__waspInstallCommand__`  | `npm install`      | `pnpm install`  |
| `__waspDevCommand__`      | `npm run dev`      | `pnpm run dev`  |
| `__waspRunScriptCommand__` | `npm run`         | `pnpm run`      |
| `__waspCommand__`         | `npm run wasp --`  | `pnpm run wasp` |

## Development Workflow

The recommended approach for developing starter templates:

1. **Create a test project**: Create a new project with the starter you want to modify
2. **Implement changes**: Make your required changes in the Wasp project
3. **Copy changes back**: Once satisfied with the implementation, copy the files from your project back to the starter templates
4. **Test the starter**: Create a new project with `wasp-cli` to verify it matches your previously created project

When copying changes back, don't include the `migrations/` directory. Starters intentionally ship without migrations, so the initial migration always matches the schema that Wasp generates. Starters that opt in through `migratesDbOnCreation` get it from `wasp new`. The rest get it when users run `wasp db migrate-dev` for the first time.
