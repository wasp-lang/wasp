# Linkly with Wasp's MCP support

A port of [Linkly](https://github.com/vincanger/linkly-api-mcp-cli) onto Wasp's experimental MCP support. It runs on the dev Wasp CLI from this checkout.

Linkly's hand-written MCP server, OAuth server (CIMD), and tool wrappers are gone. What's left is what a Wasp developer writes:

| What                                                                                                                    | Where                                                                                                                                                                                   |
| ----------------------------------------------------------------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `app.mcp`: instructions, consent and confirm routes, scopes                                                             | [`main.wasp.ts`](main.wasp.ts)                                                                                                                                                          |
| Tools: `expose.mcp` on operations (name, description, zod input/output, hints)                                          | each slice's `*.wasp.ts` ([links](src/links/links.wasp.ts), [analytics](src/analytics/analytics.wasp.ts), [docs](src/docs/docs.wasp.ts), [deep links](src/deeplinks/deeplinks.wasp.ts)) |
| Tool schemas                                                                                                            | each slice's `schemas.ts`                                                                                                                                                               |
| Operations: dashboard operations plus MCP-only ones (`expose.client: false`) reading `context.mcp`                      | each slice's `operations.ts`, [`src/deeplinks/dashboardUrl.ts`](src/deeplinks/dashboardUrl.ts), [`callerPrincipal`](src/shared/waspSession.ts)                                          |
| Consent, connections, and confirm pages wrapping `<McpConsentForm />`, `<McpConnections />`, and `<McpConfirmAction />` | [`src/oauth/ui/`](src/oauth/ui/), [`ConfirmActionPage.tsx`](src/deeplinks/ui/ConfirmActionPage.tsx)                                                                                     |

Wasp adds `McpConnection` and `McpPendingAction` to the Prisma schema automatically. Linkly's three scopes (`links:read`, `links:write`, `analytics:read`) live in `app.mcp.scopes`, and `delete_link` is marked `destructive: { describe: describeDeleteLink }` so it waits for user approval unless disabled for the connection.

## Run it

Requirements: Node 26+, Docker (for Postgres), and the dev Wasp CLI (`mise run build`, then use `mise run wasp-cli`).

```bash
cp .env.server.example .env.server
mise run wasp-cli install
mise run wasp-cli db migrate-dev
mise run wasp-cli dev # client on :3000, server on :3001, MCP at :3001/mcp
```

## Connect an AI assistant

```bash
claude mcp add --transport http linkly http://localhost:3001/mcp
```

Your browser opens Linkly's consent screen. Log in, pick permissions, and click Allow. Manage connections at `/settings/connections`.

Web-hosted clients such as claude.ai and ChatGPT need Linkly on a public HTTPS URL (for example through a tunnel), started with `wasp dev --server-url` and `--client-url`.

## Tests

```bash
npm test         # service unit tests (Vitest, against TEST_DATABASE_URL, default linkly_mcp_test)
npm run test:e2e # Playwright dashboard tests
```

## License

[MIT](LICENSE)
