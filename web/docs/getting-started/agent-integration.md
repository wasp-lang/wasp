---
title: "Agent integration: Wasp plugin for coding agents"
sidebar_label: Agent integration
description: Install the official Wasp plugin or skills in Claude Code, Cursor, Codex, and other coding agents, so they use the Wasp docs for your Wasp version.
---

import Trackable from "@site/src/components/Trackable";

# Agent integration

Wasp has an official plugin for coding agents. It gives your agent the Wasp docs, workflows, and best practices it needs to build full-stack apps with React, Node.js, and Prisma.

It installs as a plugin in [Claude Code](https://claude.com/product/claude-code) and as skills in [Cursor](https://www.cursor.com/), [Codex](https://openai.com/codex/), [Gemini CLI](https://geminicli.com/), [GitHub Copilot](https://github.com/features/copilot/cli), [OpenCode](https://opencode.ai/), and most other coding agents.

## Features

- **Docs for your Wasp version.** Your agent reads the LLM-friendly Wasp docs for the version your project uses.
- **Wasp conventions.** The plugin adds Wasp best practices to your project's memory file, such as `CLAUDE.md` or `AGENTS.md`.
- **Feature setup.** Ask your agent to add auth, a database, email, Tailwind, shadcn/ui, or other integrations.
- **Deployment.** Your agent walks you through deploying to Railway or Fly.io with the Wasp CLI, or by hand to another cloud provider.

## Installation

### Claude Code

First, add the Wasp plugin marketplace:

<Trackable event="Agent Plugin: Copy" kind="claude_plugin">

```bash
claude plugin marketplace add wasp-lang/wasp-agent-plugins
```

</Trackable>

Then install the Wasp plugin:

<Trackable event="Agent Plugin: Copy" kind="claude_plugin">

```bash
claude plugin install wasp@wasp-agent-plugins --scope project
```

</Trackable>

:::tip
We recommend installing with `project` scope so the settings are committed to git (via `settings.json`). Use `local` scope if you prefer settings that aren't committed (via `settings.local.json`).
:::

### Other Agents (Cursor, Codex, Gemini, Copilot, OpenCode, etc.)

Run the following command and select all the skills:

<Trackable event="Agent Plugin: Copy" kind="skills_cli">

<PackageManagerCommand npm="npx skills add wasp-lang/wasp-agent-plugins" />

</Trackable>

## Setup

After installing, initialize the plugin in an active agent session by explicitly invoking the `/wasp-plugin-init` skill:

<Trackable event="Agent Plugin: Copy" kind="plugin_prompt">

```
Run the '/wasp-plugin-init' skill.
```

</Trackable>

This adds Wasp knowledge to your project's `CLAUDE.md` or `AGENTS.md` file.

Next, start the development server as a background task so your agent has full insight into the running app while developing:

```
Run the 'start-dev-server' skill.
```

To see all available features and skills:

<Trackable event="Agent Plugin: Copy" kind="plugin_prompt">

```
/wasp-plugin-help
```

</Trackable>

## Learn More

Check out the [Wasp Agent Plugins repository](https://github.com/wasp-lang/wasp-agent-plugins) for more details.
