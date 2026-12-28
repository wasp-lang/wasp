import { SidebarsConfig } from "@docusaurus/plugin-content-docs";
const typedocSidebar: SidebarsConfig = {
  items: [
    { type: "doc", id: "api/@wasp/spec", label: "@wasp/spec" },
    {
      type: "category",
      label: "wasp",
      items: [
        {
          type: "category",
          label: "auth",
          items: [
            { type: "doc", id: "api/wasp/auth/providers", label: "providers" },
          ],
          link: { type: "doc", id: "api/wasp/auth" },
        },
        {
          type: "category",
          label: "client",
          items: [
            { type: "doc", id: "api/wasp/client/api", label: "api" },
            { type: "doc", id: "api/wasp/client/auth", label: "auth" },
            { type: "doc", id: "api/wasp/client/mcp", label: "mcp" },
            {
              type: "doc",
              id: "api/wasp/client/operations",
              label: "operations",
            },
            { type: "doc", id: "api/wasp/client/router", label: "router" },
            { type: "doc", id: "api/wasp/client/test", label: "test" },
            { type: "doc", id: "api/wasp/client/vite", label: "vite" },
            {
              type: "doc",
              id: "api/wasp/client/webSocket",
              label: "webSocket",
            },
          ],
          link: { type: "doc", id: "api/wasp/client" },
        },
        { type: "doc", id: "api/wasp/entities", label: "entities" },
        { type: "doc", id: "api/wasp/env", label: "env" },
        { type: "doc", id: "api/wasp/errors", label: "errors" },
        {
          type: "category",
          label: "server",
          items: [
            { type: "doc", id: "api/wasp/server/api", label: "api" },
            { type: "doc", id: "api/wasp/server/auth", label: "auth" },
            { type: "doc", id: "api/wasp/server/email", label: "email" },
            { type: "doc", id: "api/wasp/server/jobs", label: "jobs" },
            { type: "doc", id: "api/wasp/server/mcp", label: "mcp" },
            {
              type: "doc",
              id: "api/wasp/server/operations",
              label: "operations",
            },
            {
              type: "doc",
              id: "api/wasp/server/webSocket",
              label: "webSocket",
            },
          ],
          link: { type: "doc", id: "api/wasp/server" },
        },
        { type: "doc", id: "api/wasp/test", label: "test" },
      ],
      link: { type: "doc", id: "api/wasp/index" },
    },
  ],
};
export default typedocSidebar;
