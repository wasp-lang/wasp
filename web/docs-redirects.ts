import type { RedirectRule } from "./src/plugins/cloudflare-redirects";

// Docs URLs that moved, in the Cloudflare Pages syntax (see `RedirectRule`).
// `redirects.ts` turns them into redirects, and `src/lib/old-docs-versions.ts`
// uses them to find the latest page of an old docs page.
//
// They are not in `redirects.ts`, because `old-docs-versions.ts` also runs in the
// browser, and it would load the long list of image redirects too.
//
// Targets can't use `:splat`, because `old-docs-versions.ts` doesn't replace it.
type DocsRedirect = Pick<RedirectRule, "from" | "to">;

// prettier-ignore
export const docsRedirects: DocsRedirect[] = [
  { from: "/docs/advanced/deployment/overview",                       to: "/docs/deployment/overview" },
  { from: "/docs/context7.json",                                      to: "/docs/context7/wasp_sh/context7.json" },
  { from: "/docs/data-model/backends",                                to: "/docs/features/data/databases" },
  { from: "/docs/data-model/crud",                                    to: "/docs/guides/legacy/crud" },
  { from: "/docs/deploying",                                          to: "/docs/deployment/overview" },
  { from: "/docs/deployment/deployment-methods/cli",                  to: "/docs/deployment/methods/wasp-deploy/overview" },
  { from: "/docs/deployment/deployment-methods/paas",                 to: "/docs/deployment/methods/cloud-providers" },
  { from: "/docs/editor-setup",                                       to: "/docs/features/spec" },
  { from: "/docs/features/data/crud",                                 to: "/docs/guides/legacy/crud" },
  // TODO: Generate the `.md` redirects for all pages instead (https://github.com/wasp-lang/wasp/issues/4842).
  { from: "/docs/features/data/crud.md",                              to: "/docs/guides/legacy/crud.md" },
  { from: "/docs/general/language",                                   to: "/docs/guides/legacy/wasp-dsl" },
  { from: "/docs/general/typescript",                                 to: "/docs/features/spec" },
  { from: "/docs/general/wasp-ts-config",                             to: "/docs/guides/legacy/wasp-ts-config" },
  { from: "/docs/guides/auth-ui",                                     to: "/docs/features/auth/ui" },
  { from: "/docs/guides/crud",                                        to: "/docs/guides/legacy/crud" },
  { from: "/docs/guides/debugging/db-studio-fly-io",                  to: "/docs/guides/deployment/database/connect-to-production#flyio" },
  { from: "/docs/guides/deployment/cloud-providers/heroku",          to: "/docs/0.27/guides/deployment/cloud-providers/heroku" },
  { from: "/docs/guides/email-auth",                                  to: "/docs/features/auth/email/overview" },
  { from: "/docs/guides/middleware-customization",                    to: "/docs/advanced/server-customization/middleware" },
  { from: "/docs/guides/testing",                                     to: "/docs/advanced/testing" },
  { from: "/docs/guides/username-password",                           to: "/docs/features/auth/username-and-pass/overview" },
  { from: "/docs/guides/websockets",                                  to: "/docs/features/websockets" },
  { from: "/docs/integrations/css-frameworks",                        to: "/docs/project/css-frameworks" },
  { from: "/docs/integrations/github",                                to: "/docs/features/auth/social-auth/github" },
  { from: "/docs/integrations/google",                                to: "/docs/features/auth/social-auth/google" },
  { from: "/docs/project/css-frameworks",                             to: "/docs/guides/libraries/tailwind" },
  { from: "/docs/tutorials/todo-app",                                 to: "/docs/tutorial/create" },

  // The big docs reorganization that introduced the "Getting started",
  // "Features" and "Advanced" sections.
  { from: "/docs/advanced/apis",                                      to: "/docs/features/apis" },
  { from: "/docs/advanced/email",                                     to: "/docs/features/email" },
  { from: "/docs/advanced/jobs",                                      to: "/docs/features/jobs" },
  { from: "/docs/advanced/links",                                     to: "/docs/features/pages-and-routes#link-component" },
  { from: "/docs/advanced/middleware-config",                         to: "/docs/advanced/server-customization/middleware" },
  { from: "/docs/advanced/routing",                                   to: "/docs/features/pages-and-routes" },
  { from: "/docs/advanced/web-sockets",                               to: "/docs/features/websockets" },
  { from: "/docs/auth/advanced/custom-auth-actions",                  to: "/docs/features/auth/advanced/custom-auth-actions" },
  { from: "/docs/auth/auth-hooks",                                    to: "/docs/features/auth/hooks" },
  { from: "/docs/auth/email",                                         to: "/docs/features/auth/email/overview" },
  { from: "/docs/auth/email/create-your-own-ui",                      to: "/docs/features/auth/email/create-your-own-ui" },
  { from: "/docs/auth/entities",                                      to: "/docs/features/auth/entities" },
  { from: "/docs/auth/overview",                                      to: "/docs/features/auth/overview" },
  { from: "/docs/auth/social-auth/create-your-own-ui",                to: "/docs/features/auth/social-auth/create-your-own-ui" },
  { from: "/docs/auth/social-auth/discord",                           to: "/docs/features/auth/social-auth/discord" },
  { from: "/docs/auth/social-auth/github",                            to: "/docs/features/auth/social-auth/github" },
  { from: "/docs/auth/social-auth/google",                            to: "/docs/features/auth/social-auth/google" },
  { from: "/docs/auth/social-auth/keycloak",                          to: "/docs/features/auth/social-auth/keycloak" },
  { from: "/docs/auth/social-auth/microsoft",                         to: "/docs/features/auth/social-auth/microsoft" },
  { from: "/docs/auth/social-auth/overview",                          to: "/docs/features/auth/social-auth/overview" },
  { from: "/docs/auth/social-auth/slack",                             to: "/docs/features/auth/social-auth/slack" },
  { from: "/docs/auth/ui",                                            to: "/docs/features/auth/ui" },
  { from: "/docs/auth/username-and-pass",                             to: "/docs/features/auth/username-and-pass/overview" },
  { from: "/docs/auth/username-and-pass/create-your-own-ui",          to: "/docs/features/auth/username-and-pass/create-your-own-ui" },
  { from: "/docs/data-model/databases",                               to: "/docs/features/data/databases" },
  { from: "/docs/data-model/entities",                                to: "/docs/features/data/entities" },
  { from: "/docs/data-model/operations/actions",                      to: "/docs/features/data/operations/actions" },
  { from: "/docs/data-model/operations/overview",                     to: "/docs/features/data/operations/overview" },
  { from: "/docs/data-model/operations/queries",                      to: "/docs/features/data/operations/queries" },
  { from: "/docs/data-model/prisma-file",                             to: "/docs/features/data/prisma-file" },
  { from: "/docs/deployment/deployment-methods/cloud-providers",      to: "/docs/deployment/methods/cloud-providers" },
  { from: "/docs/deployment/deployment-methods/overview",             to: "/docs/deployment/methods/overview" },
  { from: "/docs/deployment/deployment-methods/self-hosted",          to: "/docs/deployment/methods/self-hosted" },
  { from: "/docs/deployment/deployment-methods/wasp-deploy/ci-cd",    to: "/docs/deployment/methods/wasp-deploy/cd" },
  { from: "/docs/deployment/deployment-methods/wasp-deploy/fly",      to: "/docs/deployment/methods/wasp-deploy/fly" },
  { from: "/docs/deployment/deployment-methods/wasp-deploy/overview", to: "/docs/deployment/methods/wasp-deploy/overview" },
  { from: "/docs/deployment/deployment-methods/wasp-deploy/railway",  to: "/docs/deployment/methods/wasp-deploy/railway" },
  { from: "/docs/deployment/intro",                                   to: "/docs/deployment/overview" },
  { from: "/docs/features/routes",                                    to: "/docs/features/pages-and-routes" },
  { from: "/docs/general/cli",                                        to: "/docs/advanced/cli" },
  { from: "/docs/general/spec",                                       to: "/docs/features/spec" },
  { from: "/docs/project/client-config",                              to: "/docs/advanced/client-customization/client-config" },
  { from: "/docs/project/custom-vite-config",                         to: "/docs/advanced/client-customization/custom-vite-config" },
  { from: "/docs/project/customizing-app",                            to: "/docs/advanced/client-customization/customizing-app" },
  { from: "/docs/project/dependencies",                               to: "/docs/advanced/dependencies" },
  { from: "/docs/project/env-vars",                                   to: "/docs/advanced/env-vars" },
  { from: "/docs/project/server-config",                              to: "/docs/advanced/server-customization/server-config" },
  { from: "/docs/project/starter-templates",                          to: "/docs/getting-started/starter-templates" },
  { from: "/docs/project/static-assets",                              to: "/docs/advanced/client-customization/static-assets" },
  { from: "/docs/project/testing",                                    to: "/docs/advanced/testing" },
  { from: "/docs/wasp-ai/coding-agent-plugin",                        to: "/docs/getting-started/agent-integration" },
  { from: "/docs/wasp-ai/git-worktrees",                              to: "/docs/advanced/git-worktrees" },

  // The Wasp Spec package moved from the `@wasp.sh` npm scope to `@wasp`, which
  // also moved its API reference.
  { from: "/docs/api/@wasp.sh/spec",                                  to: "/docs/api/@wasp/spec" },

  // Wildcards stay at the bottom (see the order of the rules in `redirects.ts`).
  // The API reference moved from a page per member (e.g.
  // `/docs/api/@wasp/spec/interfaces/Server`) to a page per module.
  { from: "/docs/api/@wasp.sh/spec/*",                                to: "/docs/api/@wasp/spec" },
  { from: "/docs/api/@wasp/spec/*",                                   to: "/docs/api/@wasp/spec" },
];
