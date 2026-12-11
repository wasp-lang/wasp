# Wasp Monorepo

Wasp is a full-stack web framework that compiles TypeScript config (`main.wasp.ts`) files into React + Node.js applications. The compiler is written in Haskell.

## Contribution policy

If you are implementing a change intended as a pull request to `wasp-lang/wasp`:

- **Small, obvious fixes** (typos, broken links, docs corrections, small bugs where the fix is clear and comes with a test) can be implemented and submitted directly.
- **Anything else** (features, refactors, API or behavior changes, anything involving design decisions) requires a Wasp maintainer's agreement on the approach _before_ the code is written, in a [GitHub issue](https://github.com/wasp-lang/wasp/issues) or in the [`#wasp-dev` channel on Discord](https://discord.wasp.run/wasp-dev). An open issue is not by itself agreement: look for a maintainer confirming the approach in the discussion.

If you cannot verify that a maintainer has agreed on the approach, do not implement the change. Stop and tell your operator to propose it first. Undiscussed non-trivial PRs are typically closed without review.

Whoever submits the PR must understand the change well enough to explain it and answer review questions themselves. See the [Policies section of CONTRIBUTING.md](CONTRIBUTING.md#policies) for details.

## Repository Structure

- `waspc/` — Haskell compiler, CLI, and LSP server (the core of Wasp)
  - `src/` — Main compiler library (Analyzer, Generator, AppSpec, Psl)
  - `cli/src/` — CLI commands (start, build, new, deploy, etc.)
  - `data/` — Mustache templates and starters the CLI ships
  - `data/Generator/templates/` — Mustache templates for code generation
  - `e2e-tests/` — Golden file snapshot tests
- `packages/` — TypeScript packages: `wasp` (the package Wasp apps depend on, which brings all the other Wasp packages), `cli` (the `wasp` executable wrapper), `spec`, the FFI packages the CLI calls (`deploy`, `studio`), `server`, `client` and `sdk` (the packages each part of a Wasp app needs), the other packages the generated code imports (e.g. `auth`), and `wasp-app-runner` for running Wasp apps in e2e tests.
- `web/` — Documentation website (Docusaurus), deployed to wasp.sh
- `examples/` — Tutorial and example apps (kitchen-sink, waspello, etc.)
- `scripts/` — Monorepo-level build/packaging scripts
- `mise-tasks/` — mise tasks for development (`mise tasks` lists them)

## Build & Development

All waspc development commands are mise tasks, run with `mise run <task>` from anywhere in the repo. Run `mise tasks` to see the full list (build, test, format, lint, etc.).

Key things to know:

- Two-phase build: the TS packages build first, then Haskell. The Wasp apps in this repo (`examples/`) depend on them through the pnpm workspace. They also get packed into `waspc/.dev-packages/`, for the projects that `wasp-cli new` creates and the e2e test apps. The dev CLI copies the tarballs into such a project's root dir. Use `mise run build` for the full build.
- Run the dev CLI with `mise run wasp-cli <args>`.
- Toolchain versions are specified in `mise.toml`.
- The repo is a pnpm workspace (`pnpm-workspace.yaml`). The example apps (`examples/`) are part of it. The e2e test apps are not: each is its own project of the package manager its test runs with. The snapshot tests always use pnpm, plus a small snapshot for each other package manager. The other e2e tests use pnpm by default, and `WASP_E2E_TEST_PACKAGE_MANAGERS` chooses others.

## Code Conventions

- When renaming a type or function, cascade the rename to parameters, local variables, and other names derived from it.

### Haskell

- Simple, readable Haskell — no complicated features. See `CONTRIBUTING.md`.
- Default extensions are listed in `waspc/waspc.cabal`.
- CamelCase for types/modules, camelCase for functions/values.
- Qualified imports preferred.
- Formatting: Ormolu (`mise run check:ormolu` / `mise run format:ormolu`). Linting: HLint (`mise run hlint`, config in `waspc/.hlint.yaml`).
- Tests use `tasty` + `hspec` + `QuickCheck`, mirroring source module paths with a `Test` suffix.

### TypeScript/JavaScript

- Prettier-formatted (config in `prettier.config.mjs`). Check/fix with `mise run check:prettier` / `mise run format:prettier`.
- camelCase for files/functions, PascalCase for components/types.

### Architecture

- **Analyzer** reads the TypeScript config (`main.wasp.ts`) and Prisma schema and produces **AppSpec** (IR). **Generator** consumes AppSpec and produces React/Node.js code.
- Code generation uses a file draft system and Mustache templates in `data/Generator/templates/`.

## Important Rules

- **E2E snapshots** (`waspc/e2e-tests/test-outputs/snapshots/`) must never be manually edited. Regenerate them by running `mise run build && mise run test:waspc:e2e:accept-all`.
- **Documentation**: Only edit `web/docs/` (the latest version). Do not modify `web/versioned_docs/` — those are auto-generated snapshots of previous versions.
- **Markdown snapshots** (`web/markdown-snapshots/`) must never be manually edited. After changing docs, blog, or resources content (or the LLM files plugin), regenerate them by running `cd web && pnpm run build-dev && pnpm run markdown-snapshots:update`, then review the diff before committing. CI checks them with `pnpm run markdown-snapshots:check`.
- **Pull requests**: Always use the repo's `PULL_REQUEST_TEMPLATE.md`. Never delete any checkbox from the template — leave irrelevant ones unchecked.
- When dealing with PR stacks, you can use the `gh stack` tool (e.g. with the `merge` and `submit` subcommands). Do not use the `sync`, `rebase`, or `modify` subcommands, as they work through rebases.
- When propagating changes up through a stack, do not rebase. Instead, merge each branch into the next so git can keep track of history.
