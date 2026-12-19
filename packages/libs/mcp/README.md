# `@wasp/lib-mcp`

Runtime library for Wasp's experimental MCP support.

## Entrypoints

- `@wasp/lib-mcp`: shared endpoint contracts and view types.
- `@wasp/lib-mcp/node`: `createWaspMcp(config)` returning `{ router, createAppRouter }`, `defineMcpTool` / `defineMcpToolFor<User>()`, store interfaces, and `McpToolError`.
- `@wasp/lib-mcp/browser`: `createMcpHooks({ callEndpoint })` and `createMcpComponents(hooks, options)`.

Read more about lib exports and versioning in the parent [README](../README.md).

## Development

```bash
pnpm test # type check + unit tests
pnpm build
```
