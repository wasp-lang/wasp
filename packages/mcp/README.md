# `@wasp/mcp`

Runtime library for Wasp's experimental MCP support.

## Entrypoints

- `@wasp/mcp`: shared endpoint contracts and view types.
- `@wasp/mcp/node`: `createWaspMcp(config)` returning `{ router, createAppRouter }`, `defineMcpTool` / `defineMcpToolFor<User>()`, store interfaces, and `McpToolError`.
- `@wasp/mcp/browser`: `createMcpHooks({ callEndpoint })` and `createMcpComponents(hooks, options)`.

Read more about lib exports and versioning in the parent [README](../README.md).

## Development

```bash
pnpm test # type check + unit tests
pnpm build
```
