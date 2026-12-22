# Linkly with Wasp's MCP support

An example link shortener and click tracker showcasing Wasp's experimental MCP support.

Wasp handles the MCP server, OAuth flow, and tool registration. The app defines:

| What                                                                                                                    | Where                                                                                                                                                                                   |
| ----------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `app.mcp`: instructions, consent and confirm routes, scopes                                                             | [`main.wasp.ts`](main.wasp.ts)                                                                                                                                                          |
| Tools: `expose.mcp` on operations (name, description, zod input/output, hints)                                          | each slice's `*.wasp.ts` ([links](src/links/links.wasp.ts), [analytics](src/analytics/analytics.wasp.ts), [docs](src/docs/docs.wasp.ts), [deep links](src/deeplinks/deeplinks.wasp.ts)) |
| Tool schemas                                                                                                            | each slice's `schemas.ts`                                                                                                                                                               |
| Operations: dashboard operations plus MCP-only ones (`expose.client: false`)                                            | each slice's `operations.ts`, [`src/deeplinks/dashboardUrl.ts`](src/deeplinks/dashboardUrl.ts), [`callerPrincipal`](src/shared/waspSession.ts)                                          |
| Consent, connections, and confirm pages wrapping `<McpConsentForm />`, `<McpConnections />`, and `<McpConfirmAction />` | [`src/oauth/ui/`](src/oauth/ui/), [`ConfirmActionPage.tsx`](src/deeplinks/ui/ConfirmActionPage.tsx)                                                                                     |

Wasp adds `McpConnection` and `McpPendingAction` to the Prisma schema automatically. Linkly's three scopes (`links:read`, `links:write`, `analytics:read`) live in `app.mcp.scopes`, and `delete_link` is marked `destructive: { describe: describeDeleteLink }` so it waits for user approval unless disabled for the connection.

## Run it

Requirements: Node 26+, Docker (for Postgres), and the development version of Wasp (`mise run build`).

The example is part of the repo's pnpm workspace, so building Wasp also installs the example's dependencies.

```bash
cp .env.server.example .env.server
pnpm run wasp db migrate-dev
pnpm run dev # client on :3000, server on :3001, MCP at :3001/mcp
```

## Connect an AI assistant

```bash
claude mcp add --transport http linkly http://localhost:3001/mcp
```

Your browser opens Linkly's consent screen. Log in, pick permissions, and click Allow. Manage connections at `/settings/connections`.

Web-hosted clients such as claude.ai and ChatGPT need Linkly on a public HTTPS URL (for example through a tunnel), started with `pnpm run dev --server-url <url> --client-url <url>`.

## Tests

Stop `pnpm run dev` first (Playwright starts its own server on ports 3000 and 3001), then start the dev database in another terminal:

```bash
pnpm run wasp db start
```

Run the unit or Playwright e2e tests:

```bash
pnpm test                             # service unit tests (Vitest, default DB linkly_mcp_test)
pnpm exec playwright install chromium # first time only
pnpm run test:e2e
```
