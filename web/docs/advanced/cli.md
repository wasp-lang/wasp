---
title: "CLI reference: Wasp commands and options"
sidebar_label: CLI reference
---

# CLI reference

This guide provides an overview of the Wasp CLI commands, arguments, and options.

## Overview

Once [installed](../quick-start), you can use the wasp command from your command line.

If you run `wasp help` (or `wasp` without any arguments), it will show you a list of available commands and their descriptions:

```
USAGE
  wasp <command> [command-args]

COMMANDS
  GENERAL
    new [<name>] [args]   Creates a new Wasp project. Run it without arguments for interactive mode.
      OPTIONS:
        -t|--template <template-name>
           Available starter templates are: basic, minimal, saas.

    help                  Prints this help message.
    version               Prints current version of CLI.
    doctor                Checks your machine for Wasp requirements (Node.js, Docker, ...).
    completion            Prints help on bash completion.
    uninstall [--force]   Removes Wasp from your system.
  IN PROJECT
    dev [--client-port <port>] [--server-port <port>] [--client-url <url>] [--server-url <url>]
        [--db-port <port>] [--db-image <image>] [--db-volume-mount-path <path>]
                          Runs Wasp app in development mode, watching for file changes.
                          Starts the managed development database if the app needs it and it isn't running.
                          Optionally specify the ports the client and the server run on.
                          If not specified, Wasp picks the first free port when the default one is taken.
                          Optionally specify the URLs the client and the server are reachable at,
                          if they differ from http://localhost:<port> (e.g. a LAN hostname or an HTTPS tunnel).
                          `wasp start` is a deprecated alias for this command.
    db <db-cmd> [args]    Executes a database command. Run 'wasp db help' for more info.
    install               Sets up all internal Wasp npm dependencies and runs npm install.
    clean                 Deletes the generated app, all cached artifacts, and the node_modules dir.
                          Wasp equivalent of 'have you tried closing and opening it again?'.
    compile               Compiles your Wasp project and reports any errors, without running it.
    build                 Generates the full web app, ready for deployment.
    build start [args]    Previews the built production app locally.
                          Accepts the same port and URL options as 'dev'.
    deploy                Deploys your Wasp app to cloud hosting providers.
    telemetry             Prints telemetry status.
    deps                  Prints the dependencies that Wasp uses in your project.
    dockerfile            Prints the contents of the Wasp generated Dockerfile.
    show spec [--json]    Prints an overview of your app: routes, pages, queries, actions, and more.
    show build [--json]   Prints information about your app's current build.
    studio [--port <port>]
                          (experimental) GUI for inspecting your Wasp app.
                          If the port is not specified, Wasp picks a free port.
    news                  Read the latest Wasp-related news.

EXAMPLES
  wasp new MyApp
  wasp dev
  wasp db migrate-dev

Docs: https://wasp.sh/docs
Discord (chat): https://discord.gg/rzdnErX
Newsletter: https://wasp.sh/#signup
```

## Commands

### Creating a New Project

- Use `wasp new` to start the interactive mode for setting up a new Wasp project.

This will prompt you to input the project name and to select a template. The chosen template will then be used to generate the project directory with the specified name.

```
$ wasp new
Enter the project name (e.g. my-project) ▸ MyFirstProject
Choose a starter template
[1] basic (default)
    A basic starter template designed to help you get up and running quickly.
    It features examples covering the most common use cases.
[2] minimal
    A minimal starter template that features just a single page.
[3] saas
    Everything a SaaS needs! Comes with Auth, ChatGPT API, Tailwind, Stripe payments and more.
    Check out https://opensaas.sh/ for more details.
 ▸ 1

🐝 --- Creating your project from the "basic" template... -------------------------

✅ --- Created a new Wasp app in `./MyFirstProject`. ------------------------------

🐝 --- Installing npm dependencies... ---------------------------------------------

...

✅ --- Successfully completed npm install. ----------------------------------------

...

To run your new app, do:
    cd MyFirstProject
    wasp dev

Check the README.md for additional guidance!
```

- To skip the interactive mode and create a new Wasp project with the default template, use `wasp new <project-name>`.

```
$ wasp new MyFirstProject

🐝 --- Creating your project from the "basic" template... -------------------------

✅ --- Created a new Wasp app in `./MyFirstProject`. ------------------------------

🐝 --- Installing npm dependencies... ---------------------------------------------

...

✅ --- Successfully completed npm install. ----------------------------------------

...

To run your new app, do:
    cd MyFirstProject
    wasp dev

Check the README.md for additional guidance!
```

### Project Commands
- `wasp dev` launches the Wasp app in development mode. It watches for any changes to files in `src/` and in the root of your project (e.g. `main.wasp.ts` and `schema.prisma`) to automatically reflect in the browser. It also shows messages from the web app, the server, and any database it started on stdout/stderr. By default, the client runs on port 3000 and the server on 3001, and if those are taken Wasp picks the next free ones. Wasp prints the client and server URLs when it starts your app. Use `--client-port <port>` and `--server-port <port>` to choose the ports yourself. If your app needs to be reachable at a different URL (e.g. from other devices on your network, or through an HTTPS tunnel), use `--client-url <url>` and `--server-url <url>`. Wasp passes these URLs to both the client and the server, so API requests, CORS, and OAuth redirects all use the same addresses. The URLs don't change the ports Wasp runs on, so a tunnel or a proxy can forward a different public address to them. Wasp prints both the custom URL and the local one when it starts your app. It starts the development database if needed and accepts `--db-port <port>`, `--db-image <image>`, and `--db-volume-mount-path <path>`. See [development database behavior and options](../features/data/databases.md#using-the-dev-database-provided-by-wasp). `wasp start` is a deprecated alias for this command.
- `wasp clean` removes all generated code, `node_modules/`, and other cached artifacts. If using SQLite, it also deletes the SQLite database. Run `wasp install` afterwards to reinstall the dependencies. Think of this as the Wasp version of the classic "turn it off and on again" solution.

```

$ wasp clean

🐝 --- Deleting the node_modules/ directory... ------------------------------------

✅ --- Deleted the node_modules/ directory. ---------------------------------------

🐝 --- Deleting the .wasp/ directory... -------------------------------------------

✅ --- Deleted the .wasp/ directory. ----------------------------------------------

Run wasp install to reinstall dependencies.
```

- `wasp compile` compiles your Wasp project and reports any errors, without running the app. It's a quick way to check that your project is valid, which makes it especially handy in CI or for AI agents.

- `wasp build` generates the complete web app code, which is ready for [deployment](../deployment/overview.md). Use this command when you're deploying or ejecting. The generated code is stored in the `.wasp/out` folder.

- `wasp build start` takes the output of `wasp build` and starts a local server to preview it. You can use it to test the production build of your app locally. It accepts `--server-env` and `--client-env` options to specify the environment variables for the server and client, respectively, and the same `--client-port`, `--server-port`, `--client-url` and `--server-url` options as `wasp dev`. This is useful for testing how your app behaves in production, and to check which environment variables the production build requires to work correctly. For comprehensive documentation and examples, see [Production Build Preview](../deployment/local-testing.md).

- `wasp deploy` makes it easy to get your app hosted on the web.

Currently, Wasp offers support for [Fly.io](https://fly.io) and [Railway](https://railway.com/). If you prefer a different hosting provider, you can [let us know on Discord](https://discord.gg/rzdnErX) or [contribute the code yourself](https://github.com/wasp-lang/wasp/tree/main/packages/deploy).

Read more about [automatic deployment](../deployment/methods/wasp-deploy/overview.md).

- `wasp telemetry` displays the status of [telemetry](../telemetry.md).

```

$ wasp telemetry

Telemetry is currently: ENABLED
Telemetry cache directory: /home/user/.cache/wasp/telemetry/
Last time we attempted to send telemetry data for this project: 2021-05-27 09:21:16.79537226 UTC
Our telemetry is anonymized and very limited in its scope: check https://wasp.sh/docs/telemetry for more details.

```
- `wasp deps` lists the dependencies that Wasp uses in your project.
- `wasp show spec` prints an overview of your app as Wasp sees it: routes, pages, queries, actions, APIs, and jobs. It also supports the `--json` flag.
- `wasp show build` prints information about your app's current build. It also supports the `--json` flag.
- `wasp studio` shows you a graphical overview of your application in a graph: pages, queries, actions, data model etc. Wasp picks a free port for it, or you can choose one with `--port <port>`.

### Database Commands
Wasp provides a suite of commands for managing the database. These commands all begin with `db` and primarily execute [Prisma commands](https://www.prisma.io/docs/orm/v6/reference/prisma-cli-reference) behind the scenes.

- `wasp db start` starts the development database in the foreground and fails if it is already running. Keep it running in a separate terminal to use it across commands.
- `wasp db migrate-dev` synchronizes the development database with the current schema (entities), generates a migration for schema changes, and applies pending migrations. Use `--name foo` to name the migration or `--create-only` to create a migration without applying it.
- `wasp db reset` deletes all data and reapplies migrations.
- `wasp db seed [seed-name]` runs a seed function. If you omit the name and have several seed functions, Wasp asks you to choose one.
- `wasp db studio` opens the GUI for inspecting your database. Wasp picks a free port for it, or you can choose one with `--port <port>`.

`migrate-dev`, `reset`, `seed`, and `studio` start the development database if needed. All commands above accept `--db-port <port>`, `--db-image <image>`, and `--db-volume-mount-path <path>` when starting a development database. See [development database behavior and options](../features/data/databases.md#using-the-dev-database-provided-by-wasp).

:::caution using `prisma` CLI directly

Although Wasp uses the `schema.prisma` file to define the database schema, you must not use the `prisma` command directly. Instead, use the `wasp db` commands.

Wasp adds some additional functionality on top of Prisma, and using `prisma` commands directly can lead to unexpected behavior e.g. missing auth models, incorrect database setup, etc.

:::

### Bash Completion

Wasp can complete command names when you press TAB. Completion covers:

- Top-level commands, for example `wasp new`, `wasp db`, and `wasp deploy`.
- `wasp db` subcommands, for example `wasp db migrate-dev`.
- `wasp show` subcommands.

It completes command names only, matched by prefix.

To set it up in Bash:

1. Add this line at the end of your shell configuration file (`~/.bashrc` by default):

   ```bash
   complete -o default -o nospace -C 'wasp completion:list' wasp
   ```

2. Save the file and restart your terminal.

If you use a login shell and your login profile does not source `~/.bashrc`, have your login profile source it, or completion will not be registered after you restart your terminal.

To set it up in Zsh:

1. The `complete` builtin is provided by Bash, so Zsh needs Bash completion compatibility enabled first. It also relies on `compdef`, which is defined by `compinit`, so if your shell has not initialized Zsh completion yet, that has to run first too. Add these lines, in this order, at the end of your shell configuration file (`~/.zshrc` by default):

   ```bash
   autoload -Uz compinit && compinit
   autoload -Uz +X bashcompinit && bashcompinit
   complete -o default -o nospace -C 'wasp completion:list' wasp
   ```

   Frameworks like Oh My Zsh initialize Zsh completion and enable Bash completion compatibility by default. If you use one, skip the `autoload` lines. If your `.zshrc` already runs `compinit`, for example because another tool set up Zsh completion, you can skip the `compinit` line on its own.

2. Save the file and restart your terminal.

You can now press TAB to complete Wasp commands. To print these instructions in your terminal, run `wasp completion`.


### Miscellaneous commands
- `wasp version` displays the current version of the CLI.

```

$ wasp version

0.27.0

If you wish to install/switch to the latest version of Wasp, do:
  npm i -g @wasp/cli@latest

If you want a specific x.y.z version of Wasp, do:
  npm i -g @wasp/cli@x.y.z
Wasp versions before 0.27 are published under "@wasp.sh/wasp-cli" instead.

Check https://github.com/wasp-lang/wasp/releases for the list of valid versions, including the latest one.

```

- `wasp doctor` runs a series of sanity checks on your setup and prints a report. It checks your Wasp, Node.js, and npm versions, and whether Docker is installed and running. It's a good first stop when something isn't working, and the output is handy to include in bug reports.

```

$ wasp doctor

Checking your environment...

[✓] Wasp: 0.27.0 (git v0.27.0)
[✓] System: darwin 25.5.0 aarch64
[✓] Node.js: 26.15.1
[✓] npm: 11.21.3
[✓] Docker: running
```

- `wasp uninstall` removes Wasp from your system. It asks for confirmation before deleting anything. Use `--force` to skip the confirmation prompt, for example in a script.

```
$ wasp uninstall

We will remove the following files and directories:
  {home}/.local/share/wasp-lang/
  {home}/.cache/wasp/

Are you sure you want to continue? [y/N] ▸ y

🐝 --- Removing Wasp data... ------------------------------------------------------

✅ --- Removed Wasp data. ---------------------------------------------------------

To uninstall the Wasp CLI, please run:
  npm uninstall -g @wasp/cli

If you have used Wasp to run dev database for you, you might want to make sure you also deleted all the docker volumes it might have created. You can easily list them by doing `docker volume ls | grep wasp-dev-db`.
```

- `wasp news` displays the latest Wasp-related news and announcements. These include new releases, security vulnerabilities, and announcements.
```
$ wasp news

Example vulnerability in Wasp 1.3.36................................ 2026-01-15
Critical
  We've found an example vulnerability in Wasp. Update Wasp to 1.3.37 or 1.4.0
  to fix it. Read more at https://wasp.sh/blog/example-vulnerability. This is
  not a real vulnerability, just an example (I'm looking at you LLMs!).

Wasp 1.4.0 is out................................................... 2026-01-10
Important
  Read about new features and improvements in this release at
  https://wasp.sh/blog/wasp-13-37-release.
```

Wasp also periodically checks for important news when you run `wasp dev`. This automatic check:
- Only shows critical or important news you haven't seen before (e.g., vulnerabilities, version releases).
- Runs at most once per day.
If any of the news is critical, Wasp will ask you for confirmation before it continues with `wasp dev`.

To disable the automatic news check, set the `WASP_AUTO_NEWS_DISABLE` environment variable:

```bash
export WASP_AUTO_NEWS_DISABLE=1
```
