# Changelog

## Unreleased

### ⚠️ Breaking Changes

Remember to check out the [migration guide](https://wasp.sh/docs/0.27/migration-guide) for step-by-step documentation on how to upgrade.

- Wasp now requires Node.js >=26.15.1 (previously >=24.22.1) and `@types/node` `^26.0.0`. ([#5329](https://github.com/wasp-lang/wasp/pull/5329), [#5793](https://github.com/wasp-lang/wasp/pull/5793))
- The Wasp Spec package is now `@wasp/spec`. ([#5159](https://github.com/wasp-lang/wasp/pull/5159))
- The Wasp CLI is now published as `@wasp/cli`. ([#5157](https://github.com/wasp-lang/wasp/pull/5157))
- Wasp now uses Prisma 6. ([#5091](https://github.com/wasp-lang/wasp/pull/5091))
- Running `npx prisma db seed` manually was unsupported and no longer works. Use `wasp db seed` instead. ([#5091](https://github.com/wasp-lang/wasp/pull/5091))
- The Wasp server's Docker image now contains only the files the server needs at runtime, which makes it about half the size. Packages that need more files can be listed in `app.server.traceDeps`. ([#5115](https://github.com/wasp-lang/wasp/pull/5115))
- The Wasp server's Docker image no longer includes `python3` and `openssl`. Apps whose server code needs them must install them in a custom Dockerfile. ([#5091](https://github.com/wasp-lang/wasp/pull/5091), [#5115](https://github.com/wasp-lang/wasp/pull/5115))
- Piping answers into Wasp's prompts (e.g. `echo my-app | wasp new`) no longer works. When stdin isn't an interactive terminal, `wasp new`, `wasp db seed` and `wasp uninstall` now fail with their `--help` text instead of prompting. Pass the answers as arguments instead. The same happens when Wasp's output isn't shown in a terminal (e.g. it goes to a file), and on CI. `wasp deploy` is not affected. ([#5005](https://github.com/wasp-lang/wasp/pull/5005), [#5563](https://github.com/wasp-lang/wasp/pull/5563))
- Removed the `wasp test` command and moved the Vitest setup into your project. You now install Vitest and the testing libraries yourself and configure them in your `vite.config.ts` with the new `waspTestConfig` helper, where Wasp used to set them up behind the scenes. The `wasp/client/test` helpers (`renderInContext` and `mockServer`) stay and work the same. ([#5060](https://github.com/wasp-lang/wasp/pull/5060))
- The server now runs with the project root as its working directory, both in development and in production, so relative paths in server code resolve from the project root instead of `.wasp/out/server`. ([#5145](https://github.com/wasp-lang/wasp/pull/5145))
- `HttpError` moved from `wasp/server` to `wasp/errors`. ([#5379](https://github.com/wasp-lang/wasp/pull/5379))
- `HttpError`'s third argument is now an options object, so its data is passed as `new HttpError(403, "Not allowed", { data })`. ([#5379](https://github.com/wasp-lang/wasp/pull/5379))
- On the client, failed requests now throw an `HttpError`, whose `data` is the `data` the error was thrown with on the server. Before, they threw an undocumented error whose `data` held the whole response body. ([#5379](https://github.com/wasp-lang/wasp/pull/5379))
- Wasp's error handler now replaces Express's default one and runs after `server.setupFn`. ([#5734](https://github.com/wasp-lang/wasp/pull/5734))
- `Link`, `NavLink`, and `routes.<name>.build()` now encode path params, so characters like `/`, `?`, and `#` stay inside the param. Make sure to pass the raw values now, otherwise params might get encoded twice. ([#5451](https://github.com/wasp-lang/wasp/pull/5451))
- Removed `wasp start db`. Use `wasp db start` instead, or let `wasp dev` start the dev database for you. ([#5399](https://github.com/wasp-lang/wasp/pull/5399))
- Wasp now requires Vite `^8.4.4` (previously `^8.1.0`). ([#5820](https://github.com/wasp-lang/wasp/pull/5820))
- Wasp now explicitly rejects `compilerOptions.noCheck: true` in `tsconfig.src.json`, since it would let type errors in your code through. This was already our supported setup. ([#5609](https://github.com/wasp-lang/wasp/pull/5609))
- Wasp now fails loudly when it detects pnpm, Yarn or Bun. ([#5623](https://github.com/wasp-lang/wasp/pull/5623))
- Wasp now requires React Router `^8.5.3` (previously `^8.0.1`). ([#5682](https://github.com/wasp-lang/wasp/pull/5682))
- Apps that list `zod` in their `package.json` now need `^4.6.7` (previously `^4.3.6`). ([#5682](https://github.com/wasp-lang/wasp/pull/5682))
- Removed Automatic CRUD (`crud()` in the Wasp Spec, `wasp/client/crud` and `wasp/server/crud`). Use regular Queries and Actions instead, as shown in the [Automatic CRUD migration guide](https://wasp.sh/docs/guides/legacy/crud). ([#5695](https://github.com/wasp-lang/wasp/pull/5695))
- In the `wasp build` output, the generated Docker image has been upgraded from Alpine 3.23 to Alpine 3.24. ([#5793](https://github.com/wasp-lang/wasp/pull/5793))
- The type of `context.user` in Operations and `api`s is now `AuthUser | null` instead of `AuthUser | undefined`, which matches its actual value for logged-out users. The type of `socket.data.user` in WebSockets now also includes `null`. ([#5813](https://github.com/wasp-lang/wasp/pull/5813))
- The client and the server now run as one app on one address, powered by [Nitro](https://nitro.build/). In development, that's `http://localhost:3000`, and nothing listens on port 3001 anymore. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- If you use social auth, the callback URLs in your providers' settings now use the app's address: `http://localhost:3000/auth/<provider>/callback` in development, and `https://<your-app>/auth/<provider>/callback` in production. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- `client.baseDir` now applies to the server's routes too, including your own APIs. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- Removed the `REACT_APP_API_URL` env var, because the client now calls the server on its own address. Building an app that still sets it fails. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- `WASP_WEB_CLIENT_URL` and `WASP_SERVER_URL` must now point to the same address, or the app doesn't start in production. You can also set only one of them, since each one defaults to the other. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- Hosting the client and the server on different addresses is no longer supported, and `deployment.mode: "split"` is now an error. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- `server.setupFn` no longer receives the HTTP `server`. In development, it now runs again each time you change your server code, in the same process. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- The global middleware from `server.middlewareConfigFn` now also runs for the requests to your app's pages. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- Wasp now reports an error when an API completely hides a page, when an API uses a path that belongs to Wasp, when a page's path is under one of Wasp's paths (`/operations`, `/up`, `/socket.io`, `/mcp-app`) or is the one of the MCP server (`/mcp`), and when one of Wasp's auth routes hides a page or an API completely. Other paths under `/auth` are free for your pages and APIs. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- The contents of `head` in the Wasp Spec are now added to the page as is, without going through Vite. Vite plugins that use `transformIndexHtml` no longer change your app's pages in production. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- `npx vite build` now builds the whole app into `.wasp/out/build`, and the Docker image that `wasp build` generates contains the client too. Pass your client env vars to it in the `WASP_CLIENT_ENV` build argument. The `bundle`, `start` and `start-production` npm scripts of the generated server are gone, run `node .wasp/out/server/startProduction.mts` instead. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- `wasp deploy` now deploys the client and the server as one service. If you deployed your app with an older version, [move it to one service](https://wasp.sh/docs/0.27/migration-guide#one-service) before you deploy it again. The `--skip-client`, `--skip-server`, `--custom-server-url` and `--client-secret` options are gone. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- `wasp dev` and `wasp build start` now ignore the `--server-port` and `--server-url` options, and print a warning if you use them. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- `config.apiUrl` from `wasp/client` and `mcpServerUrl` from `wasp/client/mcp` are now paths, not full URLs. Code like `new URL(config.apiUrl)` needs a base URL now. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))

### 🎉 New Features

- The server and the client now share one `HttpError` class, exported from `wasp/errors`. Client code can check for it with `instanceof`, and read the response's headers from its `response`. ([#5379](https://github.com/wasp-lang/wasp/pull/5379))
- `HttpError`'s status code is now available as `status`. `statusCode` still works, but is deprecated. ([#5379](https://github.com/wasp-lang/wasp/pull/5379))
- `wasp dev`, `wasp db migrate-dev`, `wasp db reset`, `wasp db seed` and `wasp db studio` now start the managed PostgreSQL dev database when your app needs it and it isn't running yet, and stop it when they finish. You no longer have to run `wasp db start` in a separate terminal first. They accept the same `--db-port`, `--db-image` and `--db-volume-mount-path` options as `wasp db start`. ([#4914](https://github.com/wasp-lang/wasp/pull/4914), [#5309](https://github.com/wasp-lang/wasp/pull/5309))
- When running multiple Wasp instances in the same project, processes will wait for each other to finish compiling, and reuse the compilation if possible. ([#4947](https://github.com/wasp-lang/wasp/pull/4947))
- We've refreshed the look of our starter templates and Wasp Studio, to match the design of our website. ([#5040](https://github.com/wasp-lang/wasp/pull/5040), [#5101](https://github.com/wasp-lang/wasp/pull/5101), [#5178](https://github.com/wasp-lang/wasp/pull/5178), [#5328](https://github.com/wasp-lang/wasp/pull/5328))
- The `basic` starter now has a built-in tutorial to help you kickstart development on your app. Older projects are unaffected. ([#5040](https://github.com/wasp-lang/wasp/pull/5040))
- `server.onError` and `client.onError` in the app spec receive every unexpected error, so apps can send them to an error tracking service like Sentry. ([#5361](https://github.com/wasp-lang/wasp/pull/5361))
- `HttpError` can now set response headers through its `headers` option. ([#5019](https://github.com/wasp-lang/wasp/pull/5019))
- Queries, Actions and `api` no longer time out after 10 seconds. This timeout was inadvertently added in Wasp 0.24 and we've now reverted it. ([#5539](https://github.com/wasp-lang/wasp/pull/5539))
- The Wasp server now logs an unhandled promise rejection and keeps running, instead of exiting. ([#5421](https://github.com/wasp-lang/wasp/pull/5421))
- Password fields in the Auth UI now have a show/hide toggle. ([#5132](https://github.com/wasp-lang/wasp/pull/5132))
- Queries and Actions can be kept on the server with `expose: { client: false }`: they get no HTTP route and no `wasp/client/operations` export, so only server code can call them. See [Keeping an operation on the server](https://wasp.sh/docs/features/data/operations/overview#keeping-an-operation-on-the-server). ([#5541](https://github.com/wasp-lang/wasp/pull/5541))
- Experimental: MCP server. Your users can connect agents like Claude, ChatGPT or Cursor to their account in your app. See [MCP server](https://wasp.sh/docs/advanced/mcp).
  - Set `app.mcp` and add `expose: { mcp: { ... } }` to the queries and actions you want as tools. Wasp runs the MCP server and the OAuth consent flow (`<McpConsentForm />` or `useMcpConsent` in `wasp/client/mcp`), and adds the `McpConnection` model to your Prisma schema. ([#5542](https://github.com/wasp-lang/wasp/pull/5542))
  - Declare `app.mcp.scopes` to let users choose what each agent may do. Agents ask for more when they need it (step-up). ([#5543](https://github.com/wasp-lang/wasp/pull/5543))
  - `<McpConnections />` or `useMcpConnections` in `wasp/client/mcp` lists the user's connected agents, where they can change or revoke what each one may do. ([#5544](https://github.com/wasp-lang/wasp/pull/5544))
  - Mark tools `destructive: true` to make each call wait for the user's approval in your app (`<McpConfirmAction />` or `useMcpConfirmAction`). Wasp adds the `McpPendingAction` model to your Prisma schema. ([#5545](https://github.com/wasp-lang/wasp/pull/5545))
  - Agents that support URL-mode elicitation open the approval page for the user and get the result as soon as they decide. ([#5680](https://github.com/wasp-lang/wasp/pull/5680))
  - Each connection is rate limited, configurable with `app.mcp.rateLimit`. ([#5546](https://github.com/wasp-lang/wasp/pull/5546))
- Email and username auth can set `passwordValidationSchema`, a Zod schema that new passwords must pass on signup and password reset. ([#5290](https://github.com/wasp-lang/wasp/pull/5290))
- The Auth UI signup and reset password forms check the password schema before submitting, so users see what to fix right away. ([#5291](https://github.com/wasp-lang/wasp/pull/5291))
- `wasp studio` and `wasp db studio` now pick a free port, and accept `--port <port>` to choose it yourself. ([#5438](https://github.com/wasp-lang/wasp/pull/5438))
- `wasp start` is now `wasp dev`. The old command still works, but is deprecated. ([#5604](https://github.com/wasp-lang/wasp/pull/5604))
- `server.setupFn` can now return a cleanup function, which Wasp calls when the server stops and before it runs `setupFn` again in development. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- When the server stops, it now finishes the requests and Jobs in progress first, so a new deployment doesn't cut them off. Errors while it stops reach `server.onError` with `source: "shutdown"`. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))
- The new `useApiUrl` hook from `wasp/client` and `useMcpServerUrl` hook from `wasp/client/mcp` return full URLs that work on prerendered pages. If you set `WASP_WEB_CLIENT_URL` when building your app, prerendered pages contain it. `wasp deploy` sets it for you on Railway and Fly. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))

### 🐞 Bug fixes

- `logout` now throws an `HttpError` when the server answers with an error, like the other auth functions. ([#5021](https://github.com/wasp-lang/wasp/pull/5021))
- The Auth UI reset password form now shows the error for an empty new password. ([#5138](https://github.com/wasp-lang/wasp/pull/5138))
- The `basic` starter's ESLint config no longer lints the generated `.wasp/` dir, and its Prettier config sorts the Tailwind classes of the starter's theme. ([#5455](https://github.com/wasp-lang/wasp/pull/5455))
- `wasp studio` now works when Wasp is installed in a path with spaces or other special characters. ([#5468](https://github.com/wasp-lang/wasp/pull/5468))
- Async `userSignupFields` getters no longer make the client `signup()` types require a `Promise`. ([#5150](https://github.com/wasp-lang/wasp/pull/5150))
- `wasp new` now rejects more edge cases of invalid project names (by @SIDDARTHAREDDY8). ([#4903](https://github.com/wasp-lang/wasp/pull/4903))
- Wasp commands running at the same time in the same project (e.g. `wasp show spec` next to `wasp dev`) no longer fail or mix up each other's `main.wasp.ts` results. ([#5054](https://github.com/wasp-lang/wasp/pull/5054))
- `wasp uninstall` no longer claims it removed Wasp data when there was nothing to remove. ([#5045](https://github.com/wasp-lang/wasp/pull/5045))
- The Wasp server now exits with an error code when it fails to start. ([#5019](https://github.com/wasp-lang/wasp/pull/5019))
- When pg-boss fails to start or a Job can't be set up (e.g. an invalid `cron`), the Wasp server now reports the real error and exits, instead of crashing with an unhandled `#<PgBoss>` rejection. ([#5734](https://github.com/wasp-lang/wasp/pull/5734))
- The Wasp server now fails to start when `PG_BOSS_NEW_OPTIONS` isn't valid JSON, instead of ignoring it and starting pg-boss with the defaults. ([#5734](https://github.com/wasp-lang/wasp/pull/5734))
- `routes.<name>.build()` no longer crashes at runtime when called without arguments on a route with an optional static segment (e.g. `/about/details?`). TypeScript now reports the missing `path` option instead. ([#5153](https://github.com/wasp-lang/wasp/pull/5153))
- Wasp commands no longer crash with `hGetLine: end of file` when they need to ask a question but stdin isn't an interactive terminal (e.g. in CI, scripts, or AI agents). They now fail with the command's `--help` text telling you how to pass the arguments non-interactively. Pressing Ctrl+D at a prompt now prints `Aborted.` and exits. ([#5005](https://github.com/wasp-lang/wasp/pull/5005))
- `wasp dev` now manages the development server process directly instead of through `nodemon`, reducing the likelihood of crashes and orphaned processes. ([#4976](https://github.com/wasp-lang/wasp/pull/4976))
- Wasp now runs subprocesses more robustly, reducing the likelihood of orphaned processes when a command is stopped. ([#5015](https://github.com/wasp-lang/wasp/pull/5015))
- Stopping a command that Wasp started no longer interrupts Wasp itself and whatever started it (e.g. an npm script or a CI shell). ([#5035](https://github.com/wasp-lang/wasp/pull/5035))
- Wasp now shuts down cleanly when it receives SIGTERM or SIGHUP (for example, when you close its terminal), stopping its subprocesses instead of leaving them running. ([#4931](https://github.com/wasp-lang/wasp/pull/4931))
- Wasp Studio no longer draws nodes on top of each other when their contents are wider than their name (e.g. an API with a long route). ([#5360](https://github.com/wasp-lang/wasp/pull/5360))
- `Link`, `NavLink`, and `routes.<name>.build()` no longer drop path params that are `0` (by @pcbeingused333). ([#5451](https://github.com/wasp-lang/wasp/pull/5451))
- `wasp db seed` now type-checks your code like `wasp dev` does. Before, it could run a seed even though a change in your app spec had broken your code's types. ([#5599](https://github.com/wasp-lang/wasp/pull/5599))
- `wasp dev` now picks up changes to routes, pages, and `client.onError` in `main.wasp.ts` without a restart. ([#5575](https://github.com/wasp-lang/wasp/pull/5575))
- `wasp dev` now restarts the server when a change to the Wasp config changes the URLs, port, or database URL that Wasp gives it (e.g. changing `client.baseDir`). Before, the server kept the old ones until something else restarted it, so links in auth emails and OAuth redirects pointed to the old client URL. ([#5607](https://github.com/wasp-lang/wasp/pull/5607))
- `wasp dev` no longer stops when a prerendered page throws. The page shows Vite's error overlay instead. ([#5076](https://github.com/wasp-lang/wasp/pull/5076))
- The local client URL is now valid when `client.baseDir` contains spaces or special characters. ([#5726](https://github.com/wasp-lang/wasp/pull/5726))
- Building the client with `npx vite build` no longer fails with `ERR_UNSUPPORTED_ESM_URL_SCHEME` on Windows, or when the project's path contains a `%` (by @Zotixxx). ([#5792](https://github.com/wasp-lang/wasp/pull/5792))
- GitHub login now works when your GitHub App has multiple callback URLs. ([#5812](https://github.com/wasp-lang/wasp/pull/5812))
- GitHub login now fails with a clear server error when Wasp can't get the emails you asked for. ([#5812](https://github.com/wasp-lang/wasp/pull/5812))
- Wasp commands (e.g. `wasp clean`) are no longer blocked by a child process left running after the Wasp command holding the project lock was killed with `kill -9` (by @Burry071). ([#5791](https://github.com/wasp-lang/wasp/pull/5791))
- WebSockets now use the new session after logging in while the socket is still connecting. Before, the socket could stay connected as the logged-out user until the page was reloaded. ([#5805](https://github.com/wasp-lang/wasp/pull/5805))

### 🔧 Small improvements

- When the Wasp CLI hits an internal error, it now tells you where to report it. Errors that asked for a bug report in their own words no longer do, so the request shows up once. ([#5560](https://github.com/wasp-lang/wasp/pull/5560))
- When Wasp can't read a version from what `node --version` or `npm --version` prints, the error now says which command it ran and points you to your installation. ([#5560](https://github.com/wasp-lang/wasp/pull/5560))
- The warnings of `wasp new` and the removal list of `wasp uninstall` now look like the other Wasp messages. ([#5795](https://github.com/wasp-lang/wasp/pull/5795))
- The Wasp CLI no longer prints colors when its output isn't shown in a terminal (e.g. it goes to a file or a pipe), when `NO_COLOR` is set to a non-empty value, or when `TERM` is `dumb`. ([#5563](https://github.com/wasp-lang/wasp/pull/5563))
- `wasp db start` now reports an already running dev database as an error. ([#5564](https://github.com/wasp-lang/wasp/pull/5564))
- The Wasp server now responds to unexpected errors with JSON instead of an HTML page, and logs errors thrown in jobs. ([#5019](https://github.com/wasp-lang/wasp/pull/5019))
- Routes added in `server.setupFn` now also respond to unexpected errors with JSON, unless your own error handler answers first. ([#5734](https://github.com/wasp-lang/wasp/pull/5734))
- The `rootComponent` now receives the current page as `children`, so rendering `children` instead of `<Outlet />` no longer shows a blank page. ([#5129](https://github.com/wasp-lang/wasp/pull/5129))
- `useQuery` no longer retries Queries that fail with a `4xx` status code (other than `408` and `429`), so client errors show up right away. ([#5131](https://github.com/wasp-lang/wasp/pull/5131))
- Added `wasp help` and `wasp db help` (also `--help` and `-h`) commands to explicitly print the CLI usage. ([#5134](https://github.com/wasp-lang/wasp/pull/5134))
- During development, errors from the Vite dev server are now also logged to the browser console and shown on the error page. ([#5136](https://github.com/wasp-lang/wasp/pull/5136))
- Starting the managed PostgreSQL dev database now fails right away with a clear error when Wasp can't connect to the Docker daemon. ([#5144](https://github.com/wasp-lang/wasp/pull/5144))
- Wasp no longer installs its own copy of Prisma on the first `wasp compile`, which saves about 200 MB of disk space. ([#5202](https://github.com/wasp-lang/wasp/pull/5202))
- New projects approve the install scripts of Prisma, esbuild, and fsevents in their `package.json`, so `npm install` no longer warns about them and they keep running once npm starts skipping unapproved scripts. Existing projects can add the same `allowScripts` block. ([#5255](https://github.com/wasp-lang/wasp/pull/5255))
- `wasp new` now creates and applies the initial database migration, so you can go straight to `wasp dev`. ([#5298](https://github.com/wasp-lang/wasp/pull/5298))
- The Auth UI reset password form now shows a password mismatch under the confirmation field. ([#5303](https://github.com/wasp-lang/wasp/pull/5303))
- `wasp dev` no longer rebundles and restarts the server after a change to a spec file (`*.wasp.ts`) that doesn't affect the server's code, like editing a comment or adding a client route. ([#5576](https://github.com/wasp-lang/wasp/pull/5576))
- `wasp dev` now starts recompiling 0.2 seconds after you save a file instead of 1 second. ([#5577](https://github.com/wasp-lang/wasp/pull/5577))
- `wasp dev` restarts the server faster after a code change, because it no longer type-checks your code twice. ([#5578](https://github.com/wasp-lang/wasp/pull/5578))
- `package.json` parsing errors now say which field is wrong. ([#5475](https://github.com/wasp-lang/wasp/pull/5475))
- The `workspaces` field in `package.json` can now use the object form (`{ "packages": [...] }`). ([#5475](https://github.com/wasp-lang/wasp/pull/5475))
- The `name` field in `package.json` is no longer required. ([#5475](https://github.com/wasp-lang/wasp/pull/5475))
- Projects created with `wasp new` now name their package manager in the `devEngines.packageManager` field of `package.json`. ([#5623](https://github.com/wasp-lang/wasp/pull/5623))
- `wasp completion:list` now explains that Bash is meant to call it when you run it yourself, instead of crashing. ([#5672](https://github.com/wasp-lang/wasp/pull/5672))
- Upgraded internal `nodemailer` to v10 and `@sendgrid/mail` to v8, and raised the minimum versions of `socket.io`, `socket.io-client`, `zod`, `rollup`, `oslo` and `cookie-parser`, so Wasp apps install those packages' security fixes. ([#5682](https://github.com/wasp-lang/wasp/pull/5682))
- The help of a command (e.g. `wasp new --help`) is now printed in the terminal's default color instead of yellow. ([#5654](https://github.com/wasp-lang/wasp/pull/5654))
- `wasp show` now prints its usage errors (e.g. for an unknown subcommand) to stderr. ([#5564](https://github.com/wasp-lang/wasp/pull/5564))
- Running a command that doesn't exist (e.g. `wasp foo`) now shows an error that names it and points to `wasp help`, instead of printing the whole usage. Running `wasp` or `wasp db` without a command prints the usage and exits with 0. ([#5655](https://github.com/wasp-lang/wasp/pull/5655))
- When you end the input at a prompt (Ctrl+D), `Aborted.` is now printed like the other messages of the command, in yellow. ([#5668](https://github.com/wasp-lang/wasp/pull/5668))
- Declining a confirmation (e.g. in `wasp uninstall`) now prints `Aborted.` to stdout, like everything else the command says, instead of stderr. ([#5668](https://github.com/wasp-lang/wasp/pull/5668))
- When the Wasp CLI hits an internal error, it now shows it the same way as its other errors. ([#5670](https://github.com/wasp-lang/wasp/pull/5670))
- `wasp uninstall` now asks you to confirm before it says that it's removing anything. ([#5614](https://github.com/wasp-lang/wasp/pull/5614))
- Every command that starts the PostgreSQL dev database now prints one line when it begins and another line when the database is ready. ([#5724](https://github.com/wasp-lang/wasp/pull/5724))

### 📖 Documentation

- The [API Reference](https://wasp.sh/docs/api) now documents everything you can import from `wasp/...` (e.g. `wasp/client/operations`, `wasp/server`), next to the Wasp Spec. ([#5148](https://github.com/wasp-lang/wasp/pull/5148))
- We've updated the styling snippets of our tutorial so the resulting app matches wasp.sh's visual style. ([#5103](https://github.com/wasp-lang/wasp/pull/5103))

## 0.26.2

This release fixes two security vulnerabilities. We recommend that you update as soon as possible, and follow the [migration guide](https://wasp.sh/docs/0.26/migration-guide#updating-to-0-26-2), which also covers what to do after you deploy.

### ⚠️ Breaking Changes

- The default `create` and `update` implementations of [Automatic CRUD](https://wasp.sh/docs/0.26/features/data/crud) now only accept the entity's own fields, and respond with a `400` for any other field. To set a relation, pass its foreign key (e.g. `userId: 5` instead of `user: { connect: { id: 5 } }`), or use a custom operation override. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))
- Email verification and password reset links sent before you deploy this version will stop working. Links already expire after 30 minutes, so this only affects users with a recent one, who will have to sign up or request a password reset again. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))

### 🐞 Bug fixes

- Fixed a critical vulnerability where an email verification or password reset token could be exchanged for a session of another user in apps with email auth and an OAuth provider. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))
- Fixed a high severity vulnerability where the default `create` and `update` operations of Automatic CRUD accepted nested writes, so a user could write to related entities and forge a session of another user. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))

## 0.26.1

### ⚠️ Breaking Changes

- Wasp now requires Node.js >=24.22.1 (previously >=24.14.1), which includes fixes for the [October 2026 Node.js security vulnerabilities](https://nodejs.org/en/blog/vulnerability/october-2026-security-releases). ([#5113](https://github.com/wasp-lang/wasp/pull/5113))

## 0.26.0

### ⚠️ Breaking Changes

Remember to check out the [migration guide](https://wasp.sh/docs/0.26/migration-guide) for step-by-step documentation on how to upgrade.

- Wasp now type-checks application code during compilation. ([#4942](https://github.com/wasp-lang/wasp/pull/4942))
- Email fields in Wasp's auth forms now use `type="text"` to support internationalized addresses. ([#4695](https://github.com/wasp-lang/wasp/pull/4695))
- SDK changes require updating `tsconfig.src.json` and copying the generated `types` directory in custom Dockerfiles. ([#4049](https://github.com/wasp-lang/wasp/pull/4049), [#4067](https://github.com/wasp-lang/wasp/pull/4067))
- Renamed the `wasp deploy fly` flags `--vm-size`, `--initial-cluster-size`, and `--volume-size` to `--db-vm-size`, `--db-initial-cluster-size`, and `--db-volume-size`, respectively. ([#4642](https://github.com/wasp-lang/wasp/pull/4642))
- `wasp deploy fly` now requires Fly CLI version 0.4.82 or newer. ([#4642](https://github.com/wasp-lang/wasp/pull/4642))
- Wasp Deploy for Railway now requires Railway CLI 5.28.0 or newer. ([#4712](https://github.com/wasp-lang/wasp/pull/4712))
- Moved internal server-only import paths under the `wasp/server/...` prefix. These paths are not part of the documented public API, but if your app imported any of them, update the import path or switch to documented public imports like `wasp/server/auth`. ([#4557](https://github.com/wasp-lang/wasp/pull/4557))
- Wasp now manages your app's URLs in development, so setting `WASP_SERVER_URL`, `WASP_WEB_CLIENT_URL`, or `REACT_APP_API_URL` yourself is now an error. Use the new `--client-url` and `--server-url` options instead (see below). ([#4692](https://github.com/wasp-lang/wasp/pull/4692))
- Wasp now manages your app's ports in development, so setting them yourself (e.g. `server.port` in `vite.config.ts`) is now an error. ([#4591](https://github.com/wasp-lang/wasp/pull/4591))
- In deployed Wasp server apps, the `PORT` environment variable is now compulsory. ([#4591](https://github.com/wasp-lang/wasp/pull/4591))
- Removed the `wasp info` command, in favor of the new `wasp show` family of commands. ([#4622](https://github.com/wasp-lang/wasp/pull/4622))
- The Wasp server's liveness check moved from `GET /` to `GET /up`. The root path is free for custom `api`s, while `/up` is now reserved by Wasp. Point health checks that probed `/` at `/up`. ([#4856](https://github.com/wasp-lang/wasp/pull/4856))

### 🎉 New Features

- `wasp start` and `wasp build start` now accept `--client-port <port>` and `--server-port <port>` arguments to choose the ports your app runs on. ([#4585](https://github.com/wasp-lang/wasp/pull/4585))
- `wasp start` will also intelligently choose ports, so that you can run multiple apps in your system simultaneously. ([#4586](https://github.com/wasp-lang/wasp/pull/4586))
- `wasp start` and `wasp build start` now accept `--client-url <url>` and `--server-url <url>` to make your app reachable at a URL other than `localhost`, such as a LAN hostname or an HTTPS tunnel. ([#4915](https://github.com/wasp-lang/wasp/pull/4915))
- You can now run dev databases for multiple Wasp projects in parallel: `wasp start db` looks for a first port instead of failing when the default one is taken, and `wasp start` automatically finds the port the database ended up on. ([#4571](https://github.com/wasp-lang/wasp/pull/4571))
- `wasp start db` now accepts a `--db-port <port>` argument to choose the port your dev database runs on (by @Nihal-Ahamed-MS). ([#4424](https://github.com/wasp-lang/wasp/issues/4424))
- Wasp now pins newly created Fly.io and Railway databases to PostgreSQL 18. Added `--db-volume-mount-path` to `wasp deploy railway launch` and `wasp deploy railway setup` for custom database images that store data elsewhere. ([#4647](https://github.com/wasp-lang/wasp/pull/4647))
- Added the `--db-vm-memory`, `--db-vm-cpus`, and `--db-vm-cpu-kind` options to `wasp deploy fly launch` and `wasp deploy fly create-db`. ([#4642](https://github.com/wasp-lang/wasp/pull/4642))
- Now Wasp fails more gracefully when multiple commands are running in the same project. ([#4504](https://github.com/wasp-lang/wasp/pull/4504))
- Added a `wasp show spec [--json]` command that prints an overview of your app as Wasp sees it: routes, pages, queries, actions, APIs, CRUDs, and jobs. ([#4451](https://github.com/wasp-lang/wasp/pull/4451))
- Added the `wasp show build [--json]` command to print information about the last build. ([#4625](https://github.com/wasp-lang/wasp/pull/4625))
- You can now customize your `tsconfig.src.json` more freely: options like `strict`, `target`, and `lib` are no longer locked, `include` and `exclude` allow extra entries, etc. Wasp still requires the options it needs to compile and bundle your project. ([#4772](https://github.com/wasp-lang/wasp/pull/4772))
- Custom `api`s can now use the `PATCH` and `HEAD` HTTP methods. ([#4852](https://github.com/wasp-lang/wasp/pull/4852), [#4860](https://github.com/wasp-lang/wasp/pull/4860), [#4867](https://github.com/wasp-lang/wasp/pull/4867))
- `wasp uninstall` now accepts `--force` to skip the confirmation prompt. ([#5003](https://github.com/wasp-lang/wasp/pull/5003))

### 🐞 Bug fixes

- Fixed TypeScript incremental compilation failing to pick up updated types. ([#4885](https://github.com/wasp-lang/wasp/pull/4885))
- Wasp's compiler now properly escapes user input in the code it generates. ([#4855](https://github.com/wasp-lang/wasp/pull/4855))
- Fixed a bug that created Railway databases without a persistent volume when using `--db-image`. Existing databases are unchanged. ([#4647](https://github.com/wasp-lang/wasp/pull/4647))
- Fixed Wasp commands failing with "resource exhausted (Too many open files)" in projects with many files under `src/`. ([#1919](https://github.com/wasp-lang/wasp/issues/1919))
- Fixed `wasp start` and `wasp db` commands hanging in some edge cases. ([#4930](https://github.com/wasp-lang/wasp/pull/4930))
- Failed OAuth logins now tell users when they cancelled the login or it expired, instead of showing an unknown error. ([#4941](https://github.com/wasp-lang/wasp/pull/4941))
- If an optimistic update’s `getQuerySpecifier` throws, `useAction` now rejects with that error instead of an unrelated `TypeError`. ([#5024](https://github.com/wasp-lang/wasp/pull/5024))

### 🔧 Small improvements

- `wasp start` now finds the managed dev database by asking Docker where the project's database container is running, instead of assuming `localhost:5432`. This means Wasp will no longer accidentally connect to an unrelated database that happens to be listening on port 5432. ([#4567](https://github.com/wasp-lang/wasp/pull/4567))
- Newly created projects no longer open the browser automatically on `wasp start`. ([#4553](https://github.com/wasp-lang/wasp/pull/4553))
- Upgraded internal `morgan` to 1.12, which fixes [CVE-2026-5078](https://www.cve.org/CVERecord?id=CVE-2026-5078), [CVE-2026-15603](https://www.cve.org/CVERecord?id=CVE-2026-15603) and [CVE-2026-87859](https://www.cve.org/CVERecord?id=CVE-2026-87859). Wasp's usage was unaffected by the vulnerabilities. ([#4573](https://github.com/wasp-lang/wasp/pull/4573), [#5032](https://github.com/wasp-lang/wasp/pull/5032))
- The `<region>` argument of `wasp deploy fly` is now case-insensitive, so e.g. `MIA` is accepted instead of being rejected as an invalid region. ([#4588](https://github.com/wasp-lang/wasp/pull/4588))
- Fixed the throttle on resending the email verification email, which checked when the last password reset email was sent instead of the last verification email. ([#4651](https://github.com/wasp-lang/wasp/pull/4651))
- Verifying an email now returns an "invalid credentials" error instead of crashing the server when the account behind the verification link no longer exists. ([#4652](https://github.com/wasp-lang/wasp/pull/4652))
- Resetting a password now logs the account out everywhere, so sessions created before the reset stop working. ([#4653](https://github.com/wasp-lang/wasp/pull/4653))
- The `OAuthData` type your auth hooks receive now properly includes the `slack` provider. ([#4655](https://github.com/wasp-lang/wasp/pull/4655))
- Password reset now rejects an invalid or expired token before it looks at the new password, so someone without a valid reset link can no longer probe your app's password rules. ([#4657](https://github.com/wasp-lang/wasp/pull/4657))
- `onBeforeSignup` now runs before `userSignupFields` on every signup method: email, username and password, and OAuth. ([#4659](https://github.com/wasp-lang/wasp/pull/4659))
- Improved the wording of some CLI messages. ([#4717](https://github.com/wasp-lang/wasp/pull/4717))
- Email validation now accepts internationalized addresses such as `jürgen@münchen.de`, accepts addresses typed in uppercase, and no longer accepts a string that merely contains an address somewhere inside it. ([#1392](https://github.com/wasp-lang/wasp/issues/1392))
- The email verification email now goes to the address Wasp stores (emails are stored lowercased) instead of the address exactly as typed, so it matches where the password reset email is sent. ([#1392](https://github.com/wasp-lang/wasp/issues/1392))
- Telemetry now also reports the CPU architecture (e.g. `x86_64`, `aarch64`). ([#4918](https://github.com/wasp-lang/wasp/pull/4918))
- The generated server and the database seed script are now bundled separately. ([#4995](https://github.com/wasp-lang/wasp/pull/4995))
- `Link` and `NavLink` now accept the same `search` values as `routes.X.build`, including `URLSearchParams`, query strings, and key/value arrays. ([#5029](https://github.com/wasp-lang/wasp/pull/5029))
- `wasp/client/router` now exports the `LinkProps` and `NavLinkProps` types, so you can build type-safe wrappers around `Link` and `NavLink`. ([#5027](https://github.com/wasp-lang/wasp/pull/5027))
- When an app uses the Dummy email sender, Wasp's signup and forgot password forms now point to the `wasp start` terminal for the sent emails. ([#5026](https://github.com/wasp-lang/wasp/pull/5026))
- `wasp db migrate-dev`, `wasp db reset` and `wasp db studio` no longer build the SDK before running. ([#4996](https://github.com/wasp-lang/wasp/pull/4996))

## 0.25.1

This release fixes two security vulnerabilities. We recommend that you update as soon as possible, and follow the [migration guide](https://wasp.sh/docs/0.25/migration-guide#updating-to-0-25-1), which also covers what to do after you deploy.

### ⚠️ Breaking Changes

- The default `create` and `update` implementations of [Automatic CRUD](https://wasp.sh/docs/0.25/data-model/crud) now only accept the entity's own fields, and respond with a `400` for any other field. To set a relation, pass its foreign key (e.g. `userId: 5` instead of `user: { connect: { id: 5 } }`), or use a custom operation override. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))
- Email verification and password reset links sent before you deploy this version will stop working. Links already expire after 30 minutes, so this only affects users with a recent one, who will have to sign up or request a password reset again. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))

### 🐞 Bug fixes

- Fixed a critical vulnerability where an email verification or password reset token could be exchanged for a session of another user in apps with email auth and an OAuth provider. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))
- Fixed a high severity vulnerability where the default `create` and `update` operations of Automatic CRUD accepted nested writes, so a user could write to related entities and forge a session of another user. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))

## 0.25.0

### ⚠️ Breaking Changes

Remember to check out the [migration guide](https://wasp.sh/docs/migration-guide) for step-by-step documentation on how to upgrade.

- Upgraded Vite to v8 and Vitest to v4.1. ([#4423](https://github.com/wasp-lang/wasp/pull/4423))
- Upgraded Wasp's TypeScript support to TypeScript v6. ([#4401](https://github.com/wasp-lang/wasp/pull/4401))
- Upgraded React Router from v7 to v8. The upgrade is backwards compatible. ([#4433](https://github.com/wasp-lang/wasp/pull/4433))
- Removed internal `wasp/...` paths that were not part of the documented public API. If your app imported any of these private paths, switch to documented public imports like `wasp/client/operations`, `wasp/server/operations`, `wasp/server/auth`, and `wasp/serialization`. ([#4351](https://github.com/wasp-lang/wasp/pull/4351))
- Removed the Wasp Language Server functionality, since it's not needed anymore in the Wasp Spec. ([#4335](https://github.com/wasp-lang/wasp/pull/4335))

### 🎉 New Features

- We now have a Linux ARM64 build of Wasp available! That means that Wasp can now run on e.g. the Raspberry Pi or Docker on Apple Silicon. `npm install -g @wasp.sh/wasp-cli` will automatically install the correct version for your system. ([#4435](https://github.com/wasp-lang/wasp/pull/4435))
- A route's `prerender` option now also accepts an array of paths, so you can prerender specific instances of a dynamic route (e.g. `prerender: ["/blog/intro", "/blog/changelog"]` for a `/blog/:slug` route). ([#4318](https://github.com/wasp-lang/wasp/pull/4318))
- Added [Resend](https://resend.com) as an email sender provider, usable via `provider: "Resend"` and the `RESEND_API_KEY` environment variable. ([#4381](https://github.com/wasp-lang/wasp/pull/4381))
- Added a `wasp doctor` command that runs common sanity checks on your setup to check that Wasp can work correctly, and prints a report. ([#4283](https://github.com/wasp-lang/wasp/pull/4283))

### 🐞 Bug fixes

- Fixed a race condition where `useAuth()` could return stale user data after an action that modifies the `User` entity (by @okxint). ([#4343](https://github.com/wasp-lang/wasp/issues/4343))

### 🔧 Small improvements

- The `wasp compile` command is now listed in `wasp`'s usage output and bash completion, making it easier to discover. ([#4456](https://github.com/wasp-lang/wasp/pull/4456))
- `wasp deps` no longer shows internal Wasp packages in its output (by @okxint). ([#4342](https://github.com/wasp-lang/wasp/issues/4342))
- `tsconfig.wasp.json`'s `include` now accepts extra globs in addition to the required Wasp entries, so you can keep helpers and libraries used by your `.wasp.ts` files in the same TS project. ([#4398](https://github.com/wasp-lang/wasp/pull/4398))
- Improved some prerendering internals for a faster first paint and more accurate lazy-loading of pages. ([#4428](https://github.com/wasp-lang/wasp/pull/4428))
- If you're writing a Wasp Spec library, you can now throw your own `WaspSpecUserError` from `@wasp.sh/spec` to report configuration problems the same way Wasp does. ([#4448](https://github.com/wasp-lang/wasp/pull/4448))
- The Wasp Spec package now exports the config object types for its constructors from `@wasp.sh/spec`, so libraries built on top of the Spec can reuse the type of a constructor's optional config argument. ([#4447](https://github.com/wasp-lang/wasp/pull/4447))
- The Wasp Spec package is now published to npm, for easier consumption by libraries outside of Wasp projects. Most users don't need to install it directly, since the Wasp CLI will manage it for you. ([#4461](https://github.com/wasp-lang/wasp/pull/4461))
- Listing the same entity more than once in a query or action's `entities` now fails with a clear error. ([#4455](https://github.com/wasp-lang/wasp/pull/4455))

## 0.24.1

This release fixes two security vulnerabilities. We recommend that you update as soon as possible, and follow the [migration guide](https://wasp.sh/docs/0.24/migration-guide#updating-to-0-24-1), which also covers what to do after you deploy.

### ⚠️ Breaking Changes

- The default `create` and `update` implementations of [Automatic CRUD](https://wasp.sh/docs/0.24/data-model/crud) now only accept the entity's own fields, and respond with a `400` for any other field. To set a relation, pass its foreign key (e.g. `userId: 5` instead of `user: { connect: { id: 5 } }`), or use a custom operation override. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))
- Email verification and password reset links sent before you deploy this version will stop working. Links already expire after 30 minutes, so this only affects users with a recent one, who will have to sign up or request a password reset again. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))

### 🐞 Bug fixes

- Fixed a critical vulnerability where an email verification or password reset token could be exchanged for a session of another user in apps with email auth and an OAuth provider. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))
- Fixed a high severity vulnerability where the default `create` and `update` operations of Automatic CRUD accepted nested writes, so a user could write to related entities and forge a session of another user. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))

## 0.24.0

### ⚠️ Breaking Changes

Remember to check out the [migration guide](https://wasp.sh/docs/migration-guides/migrate-from-0-23-to-0-24) for step-by-step documentation on how to upgrade.

- The Wasp TS config (`main.wasp.ts`) is now called the Wasp Spec, and it should import from `@wasp.sh/spec` instead of `wasp-config`. ([#4153](https://github.com/wasp-lang/wasp/pull/4153))
- Wasp now requires `vitest` to be listed in your project's `devDependencies`. ([#4182](https://github.com/wasp-lang/wasp/pull/4182))
- Removed `wasp new:ai` and the `ai-generated` starter template. ([#4280](https://github.com/wasp-lang/wasp/pull/4280))
- Requests from the client to the server, including Queries and Actions, now time out after 10 seconds. Before, they waited indefinitely. ([#4004](https://github.com/wasp-lang/wasp/pull/4004))

### 🎉 New Features

- The `api` export from `wasp/client/api` is now a [Ky](https://github.com/sindresorhus/ky) instance instead of Axios for improved performance and smaller final size. ([#4004](https://github.com/wasp-lang/wasp/pull/4004))
- Wasp TS spec now properly sets the `NODE_ENV` environment variable depending on which command you use to run Wasp. ([#4087](https://github.com/wasp-lang/wasp/pull/4087))
- Added a type-safe `NavLink` component, mirroring `react-router`'s `NavLink` API (with `isActive`, `isPending`, `isTransitioning` render-prop helpers). ([#4104](https://github.com/wasp-lang/wasp/pull/4104))
- Wasp TS spec now supports real JS imports, letting you import values in `main.wasp.ts` and pass them directly instead of using import objects like `{ import, from }`. ([#4143](https://github.com/wasp-lang/wasp/pull/4143))

### 🐞 Bug fixes

- Fixed a race condition in development mode that could potentially load the app's JS bundle before the Vite runtime, causing the app to fail the load with a "Can't detect preamble" error. ([#4258](https://github.com/wasp-lang/wasp/issues/4258))
- Fixed `wasp deploy railway launch` sometimes producing a crashed server with an empty `DATABASE_URL`. Wasp now waits for the database service to finish deploying before setting up the other services. ([#4291](https://github.com/wasp-lang/wasp/pull/4291))
- Fixed a bug where `wasp deploy railway launch` wouldn't correctly build the Wasp app client if the `/` route was not prerendered. ([#4293](https://github.com/wasp-lang/wasp/pull/4293))

### 🔧 Small improvements

- Wasp now also validates `tsconfig.wasp.json` and the root `tsconfig.json` in TS spec projects, and tsconfig validation errors now mention which `tsconfig.*.json` file caused them. ([#3911](https://github.com/wasp-lang/wasp/pull/3911))
- The npm package now shows a clear error when installed on an unsupported Node.js version. ([#4268](https://github.com/wasp-lang/wasp/pull/4268))

### 📖 Documentation

- We now have a [SEO & GEO optimization guide](https://wasp.sh/docs/guides/optimization/seo). ([#4264](https://github.com/wasp-lang/wasp/pull/4264))

## 0.23.1

This release fixes two security vulnerabilities. We recommend that you update as soon as possible, and follow the [migration guide](https://wasp.sh/docs/0.23/migration-guides/migrate-from-0-22-to-0-23#updating-to-0-23-1), which also covers what to do after you deploy.

### ⚠️ Breaking Changes

- The default `create` and `update` implementations of [Automatic CRUD](https://wasp.sh/docs/0.23/data-model/crud) now only accept the entity's own fields, and respond with a `400` for any other field. To set a relation, pass its foreign key (e.g. `userId: 5` instead of `user: { connect: { id: 5 } }`), or use a custom operation override. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))
- Email verification and password reset links sent before you deploy this version will stop working. Links already expire after 30 minutes, so this only affects users with a recent one, who will have to sign up or request a password reset again. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))

### 🐞 Bug fixes

- Fixed a critical vulnerability where an email verification or password reset token could be exchanged for a session of another user in apps with email auth and an OAuth provider. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))
- Fixed a high severity vulnerability where the default `create` and `update` operations of Automatic CRUD accepted nested writes, so a user could write to related entities and forge a session of another user. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))

## 0.23.0

### ⚠️ Breaking Changes

Remember to check out the [migration guide](https://wasp.sh/docs/migration-guides/migrate-from-0-22-to-0-23) for step-by-step documentation on how to upgrade.

- Wasp now requires Node.js >=24.14.1 (previously >=22.22.2). ([#4010](https://github.com/wasp-lang/wasp/pull/4010))
- Wasp now requires TypeScript version 5.9.3 (previously 5.8.2). ([#4010](https://github.com/wasp-lang/wasp/pull/4010))
- The HTML file for the final built web app has changed from `index.html` to `200.html`. ([#3981](https://github.com/wasp-lang/wasp/pull/3981))

### 🎉 New Features

- Routes can now be prerendered at build time by setting `prerender: true`. Prerendered routes are served as static HTML for faster load times and better SEO. ([#3982](https://github.com/wasp-lang/wasp/pull/3982))

### 🐞 Bug fixes

- Updated `wasp deploy railway` to work with the Railpack builder. ([#3981](https://github.com/wasp-lang/wasp/pull/3981))
- Client env validation plugin no longer crashes when the user's client env schema file uses bundler features. ([#4054](https://github.com/wasp-lang/wasp/pull/4054))

- `wasp deploy railway` now correctly configures the client service for SPA routing by providing a custom Caddyfile and pinning the Railpack builder. ([#3981](https://github.com/wasp-lang/wasp/pull/3981))

### 🔧 Small improvements

- Updated our `wasp deploy` tool to support the new `200.html` SPA fallback. ([#3981](https://github.com/wasp-lang/wasp/pull/3981))
- New Wasp projects now include an `.npmrc` with `min-release-age=7` for supply chain protection. ([#4016](https://github.com/wasp-lang/wasp/pull/4016))

### 📖 Documentation

- Updated deployment guides for Fly.io, Railway, Netlify, and Cloudflare to work with the new `200.html` SPA fallback. ([#3981](https://github.com/wasp-lang/wasp/pull/3981))
- Added guide for deploying on Render. ([#4055](https://github.com/wasp-lang/wasp/pull/4055))

## 0.22.1

This release fixes two security vulnerabilities. We recommend that you update as soon as possible, and follow the [migration guide](https://wasp.sh/docs/0.22/migration-guides/migrate-from-0-21-to-0-22#updating-to-0-22-1), which also covers what to do after you deploy.

### ⚠️ Breaking Changes

- The default `create` and `update` implementations of [Automatic CRUD](https://wasp.sh/docs/0.22/data-model/crud) now only accept the entity's own fields, and respond with a `400` for any other field. To set a relation, pass its foreign key (e.g. `userId: 5` instead of `user: { connect: { id: 5 } }`), or use a custom operation override. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))
- Email verification and password reset links sent before you deploy this version will stop working. Links already expire after 30 minutes, so this only affects users with a recent one, who will have to sign up or request a password reset again. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))

### 🐞 Bug fixes

- Fixed a critical vulnerability where an email verification or password reset token could be exchanged for a session of another user in apps with email auth and an OAuth provider. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))
- Fixed a high severity vulnerability where the default `create` and `update` operations of Automatic CRUD accepted nested writes, so a user could write to related entities and forge a session of another user. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))

## 0.22.0

### ⚠️ Breaking Changes

Remember to check out the [migration guide](https://wasp.sh/docs/migration-guides/migrate-from-0-21-to-0-22) for step-by-step documentation on how to upgrade.

- Wasp now requires Node.js version >=v22.22.2 (previously >=v22.12.0) due to the [March 2026 Node.js security releases](https://nodejs.org/en/blog/vulnerability/march-2026-security-releases). ([#3989](https://github.com/wasp-lang/wasp/pull/3989))
- In the `wasp build` output, the generated Docker image has been upgraded from Alpine 3.20 to Alpine 3.23. ([#3989](https://github.com/wasp-lang/wasp/pull/3989))
- Upgraded the Zod version used for env validation to Zod v4. If you use custom env validation schemas, you may need to update them to be compatible with the latest Zod API. ([#3879](https://github.com/wasp-lang/wasp/pull/3879))
- HTML head tags specified in `app.head` must now be valid React JSX. ([#3855](https://github.com/wasp-lang/wasp/pull/3855))
- Page routes are now loaded lazily by default. You can set `lazy: false` per-route to disable this behavior. ([#3891](https://github.com/wasp-lang/wasp/pull/3891))

### 🎉 New Features

- The Wasp TS config file (`*.wasp.ts`) now supports async logic in the default export, enabling use cases like file-based routing and dynamic configuration. ([#3900](https://github.com/wasp-lang/wasp/pull/3900))
- Wasp AI (`wasp new:ai`) now accepts any model name string, letting the OpenAI API validate it. The interactive CLI still offers curated GPT-5 options for convenience. ([#3904](https://github.com/wasp-lang/wasp/pull/3904))
- The `wasp.version` field now accepts any valid npm-compatible version range (e.g. `>=0.15.0 <0.22.0`, `~0.21.0`, `0.21.x`) instead of only `^x.y.z`. ([#3921](https://github.com/wasp-lang/wasp/pull/3921))
- Page routes are now lazy-loaded using React Router's `lazy` property, greatly reducing the initial download size for apps with many routes. ([#3891](https://github.com/wasp-lang/wasp/pull/3891))

### 🐞 Bug fixes

- `wasp deploy fly` now correctly computes Fly app basenames when the app name contains `-client` or `-server`. ([#3983](https://github.com/wasp-lang/wasp/pull/3983))
- Projects created with `wasp new` were missing their `.gitignore` file. ([#3870](https://github.com/wasp-lang/wasp/pull/3870))

### 🔧 Small improvements

- The `wasp-config` package is now installed from a local copy inside the project (`.wasp/wasp-config/`) instead of directly from the global Wasp data directory. This makes projects more self-contained and avoids issues with npm resolving paths outside the project. ([#3861](https://github.com/wasp-lang/wasp/pull/3861))
- `REACT_APP_API_URL` is now **required** when building the client for production (it no longer defaults to any value). In development mode, it still defaults to the local server URL. This prevents silently broken production deployments where the client can't reach the server. ([#3740](https://github.com/wasp-lang/wasp/pull/3740))
- The `wasp()` Vite plugin now enforces certain Vite config options that Wasp requires (e.g. `base`, `envPrefix`, `build.outDir`) and throws an error if the user tries to override them. ([#3771](https://github.com/wasp-lang/wasp/pull/3771))
- Upgraded our internal `nodemailer` dependency to v8.0.1 to address [a possible security issue](https://github.com/advisories/GHSA-rcmh-qjqh-p98v). ([#3756](https://github.com/wasp-lang/wasp/pull/3756))
- In the Vite config, removing the `server.open` field will no longer open the browser on `wasp start`. ([3831](https://github.com/wasp-lang/wasp/pull/3831))
- Wasp now validates that `vite.config.ts` (or `vite.config.js`) exists in your project at compile time, and warns if it's missing the `wasp` plugin import. ([#3863](https://github.com/wasp-lang/wasp/pull/3863))
- Wasp now prefixes env validation errors with the name of the field that failed the validation ([#3876](https://github.com/wasp-lang/wasp/pull/3876))
- Wasp now validates your `tsconfig.json` before analyzing the rest of the code. If something is off, you'll get a clear error message as soon as possible ([#3907](https://github.com/wasp-lang/wasp/issues/3907))
- Wasp now properly uses ANSI formatting in env validation errors ([#3877](https://github.com/wasp-lang/wasp/pull/3877))

## 0.21.2

This release fixes two security vulnerabilities. We recommend that you update as soon as possible, and follow the [migration guide](https://wasp.sh/docs/0.21/migration-guides/migrate-from-0-20-to-0-21#updating-to-0-21-2), which also covers what to do after you deploy.

### ⚠️ Breaking Changes

- The default `create` and `update` implementations of [Automatic CRUD](https://wasp.sh/docs/0.21/data-model/crud) now only accept the entity's own fields, and respond with a `400` for any other field. To set a relation, pass its foreign key (e.g. `userId: 5` instead of `user: { connect: { id: 5 } }`), or use a custom operation override. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))
- Email verification and password reset links sent before you deploy this version will stop working. Links already expire after 30 minutes, so this only affects users with a recent one, who will have to sign up or request a password reset again. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))

### 🐞 Bug fixes

- Fixed a critical vulnerability where an email verification or password reset token could be exchanged for a session of another user in apps with email auth and an OAuth provider. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))
- Fixed a high severity vulnerability where the default `create` and `update` operations of Automatic CRUD accepted nested writes, so a user could write to related entities and forge a session of another user. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))

## 0.21.1

### 🐞 Bug fixes

- The new Microsoft auth provider was not exposed in the Wasp TypeScript Config. ([#3762](https://github.com/wasp-lang/wasp/pull/3762))

## 0.21.0

### ⚠️ Breaking Changes

Remember to check out the [migration guide](https://wasp.sh/docs/migration-guides/migrate-from-0-20-to-0-21) for step-by-step documentation on how to upgrade.

- Wasp now requires the `wasp()` plugin in your `vite.config.ts` file. You can import the plugin from `wasp/client/vite` and add it as the first plugin in your Vite configuration. ([#3652](https://github.com/wasp-lang/wasp/pull/3652))
- User projects must now provide their own `public/manifest.json` file. This file is no longer auto-generated by Wasp. ([#3652](https://github.com/wasp-lang/wasp/pull/3652))
- Wasp no longer provides Tailwind CSS dependencies automatically. You must install them yourself. ([#3571](https://github.com/wasp-lang/wasp/pull/3571))
- Wasp now uses **Vitest 4** for testing. ([#3580](https://github.com/wasp-lang/wasp/pull/3580))
- Removed the `.wasp/build` directory. Wasp now only uses `.wasp/out` for generated code, both in development and production mode. ([#3540](https://github.com/wasp-lang/wasp/pull/3540))
- The Wasp SDK is now used as a workspace instead of a dependency. This avoids dependency resolution issues and further improves reliability of Wasp projects. ([#3544](https://github.com/wasp-lang/wasp/pull/3544))
- Wasp now uses **React Router 7**. The package has been renamed from `react-router-dom` to `react-router`, so you'll need to update your imports. ([#3490](https://github.com/wasp-lang/wasp/pull/3490), [#3658](https://github.com/wasp-lang/wasp/pull/3658))
- Wasp no longer generates `netlify.toml` in the `.wasp/out/web-app` dir. If you're deploying to Netlify, you'll need to add it manually. ([#3665](https://github.com/wasp-lang/wasp/pull/3665))
- If you are manually deploying the client app, you now build it with `npx vite build` from the project root instead of running `npm run build` inside `.wasp/out/web-app`. The build output is still in `.wasp/out/web-app/build`. ([#3652](https://github.com/wasp-lang/wasp/pull/3652))
- The `REACT_APP_API_URL` environment variable is no longer supported for specifying a custom server URL during deployment. Use the new `--custom-server-url` CLI option instead. ([#3674](https://github.com/wasp-lang/wasp/pull/3674))

### 🎉 New Features

- **User-land Vite configuration**: Wasp runs Vite in your project root and no longer in `.wasp/out/web-app` dir. Your `vite.config.ts` is the source of truth for Vite configuration. ([#3652](https://github.com/wasp-lang/wasp/pull/3652))
- The `wasp()` plugin accepts options to customize the underlying `@vitejs/plugin-react` behavior. ([#3652](https://github.com/wasp-lang/wasp/pull/3652))
- Wasp apps can now offer login with Microsoft (both consumer and Entra accounts) (by @Pipboyguy). ([#3637](https://github.com/wasp-lang/wasp/pull/3637))
- Wasp can now be installed through `npm`. ([#3525](https://github.com/wasp-lang/wasp/pull/3525))
- Wasp now supports Tailwind CSS v4. ([#3571](https://github.com/wasp-lang/wasp/pull/3571))
- Wasp now allows you to override built-in dependencies (advanced, best-effort support only). ([#3643](https://github.com/wasp-lang/wasp/pull/3643))

### 🐞 Bug fixes

- Fixed an issue where if Wasp was installed from npm, `wasp new` would not work correctly. ([#3585](https://github.com/wasp-lang/wasp/pull/3585))
- Fixed an issue where the `Link` component might not update with the values of `search` and `hash` (by @Pipboyguy). ([#3633](https://github.com/wasp-lang/wasp/pull/3633))
- We now support Railway CLI v4.18.1 and greater on `wasp deploy railway`. ([#3667](https://github.com/wasp-lang/wasp/pull/3667))
- Wasp TS spec now validates declaration names. ([#3721](https://github.com/wasp-lang/wasp/pull/3721))
- Fixed Railway deployment failing when the project name contains special characters (e.g., `kitchen-sink-0.20.0`). ([#3673](https://github.com/wasp-lang/wasp/pull/3673))

### 📖 Documentation

- Upgraded the installation instructions throughout the docs to the new npm installation method. ([#3630](https://github.com/wasp-lang/wasp/pull/3630))
- The Wasp docs now include a "Guides" section, with step-by-step tutorials on how to use popular libraries and tools with Wasp. Check them out at https://wasp.sh/docs/guides! ([#3597](https://github.com/wasp-lang/wasp/pull/3597))

### 🔧 Small improvements

- We've unlinked Wasp from any specific Tailwind CSS version, so in the future you can adopt new Tailwind CSS versions at your own pace, independently of Wasp. ([#3571](https://github.com/wasp-lang/wasp/pull/3571))
- `wasp new` now shows a helpful message when the specified template has not been updated to the latest Wasp version. ([#3511](https://github.com/wasp-lang/wasp/pull/3511))
- Running a Wasp in development or production mode won't modify your `package-lock.json` file anymore. ([#3540](https://github.com/wasp-lang/wasp/pull/3540))
- We updated the `basic` starter template to the latest best practices for React 19 + TypeScript apps. This applies to new projects created with `wasp new -t basic`, and older projects are unaffected. ([#3572](https://github.com/wasp-lang/wasp/pull/3572))
- We updated the testing environment to JSDOM 27 for more up-to-date mocking. ([#3580](https://github.com/wasp-lang/wasp/pull/3580))
- We updated our API mocking to MSW 2 for better performance and reliability. ([#3580](https://github.com/wasp-lang/wasp/pull/3580))
- `wasp info` now tells you if the last compilation was done in development or production mode. ([#3612](https://github.com/wasp-lang/wasp/pull/3612))
- `wasp uninstall` now supports the npm installation method. ([#3620](https://github.com/wasp-lang/wasp/pull/3620))
- Added anonymous usage analytics to the npm package installer to help us understand how Wasp is being installed. You can disable this by setting `WASP_TELEMETRY_DISABLE=1`. ([#3619](https://github.com/wasp-lang/wasp/pull/3619))
- Improved error messages when using dependencies that are incompatible with internal Wasp dependencies. ([#3655](https://github.com/wasp-lang/wasp/pull/3655))
- Removed a Rollup version override, since the upstream Rollup issue has been fixed. ([#3654](https://github.com/wasp-lang/wasp/pull/3654))
- The dev compiler file watcher now ignores `.DS_Store` files, preventing unnecessary recompilations on macOS. ([#3734](https://github.com/wasp-lang/wasp/pull/3734))
- Added guardrails to avoid installing Wasp through the installer or npm methods when the other method is already being used. ([#3711](https://github.com/wasp-lang/wasp/pull/3711))

## 0.20.3

This release fixes two security vulnerabilities. We recommend that you update as soon as possible, and follow the [migration guide](https://wasp.sh/docs/0.20/migration-guide#updating-to-0-20-3), which also covers what to do after you deploy.

### ⚠️ Breaking Changes

- The default `create` and `update` implementations of [Automatic CRUD](https://wasp.sh/docs/0.20/data-model/crud) now only accept the entity's own fields, and respond with a `400` for any other field. To set a relation, pass its foreign key (e.g. `userId: 5` instead of `user: { connect: { id: 5 } }`), or use a custom operation override. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))
- Email verification and password reset links sent before you deploy this version will stop working. Links already expire after 30 minutes, so this only affects users with a recent one, who will have to sign up or request a password reset again. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))

### 🐞 Bug fixes

- Fixed a critical vulnerability where an email verification or password reset token could be exchanged for a session of another user in apps with email auth and an OAuth provider. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))
- Fixed a high severity vulnerability where the default `create` and `update` operations of Automatic CRUD accepted nested writes, so a user could write to related entities and forge a session of another user. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))

## 0.20.2

### 🐞 Bug fixes

- Backported npm migration guardrails to 0.20.2 to prevent users to have both installer- and npm-based versions of Wasp at the same time. ([#3743](https://github.com/wasp-lang/wasp/pull/3743))

## 0.20.1

### 🎉 New Features

- `wasp news` - A new command you can use to stay up to date with the latest Wasp announcements and releases directly from your terminal. Wasp also periodically notifies you of important news (such as security vulnerabilities) during `wasp start`. You can disable this behavior by setting `WASP_AUTO_NEWS_DISABLE=1`. ([#3549](https://github.com/wasp-lang/wasp/pull/3549)).

## 0.20.0

### ⚠️ Breaking Changes

Remember to check out the [migration guide](https://wasp.sh/docs/migration-guides/migrate-from-0-19-to-0-20) for step-by-step documentation on how to upgrade.

- Wasp now uses **React 19**! ([#3489](https://github.com/wasp-lang/wasp/pull/3489))
  - Check the following upgrade guide to see how to update your code: https://react.dev/blog/2024/04/25/react-19-upgrade-guide.
  - For Wasp-related updates, check the migration guide above.

### 🎉 New Features

- You can now use the `--force` flag with `wasp db reset` to run the database reset non-interactively ([#3480](https://github.com/wasp-lang/wasp/pull/3480))

### 🐞 Bug fixes

- Fixed `onAfterEmailVerified` hook being called twice while in development mode. ([#3458](https://github.com/wasp-lang/wasp/pull/3458))

### 🔧 Small improvements

- Wasp returns a proper exit code when `wasp db seed` and `wasp db reset` fail. ([#3414](https://github.com/wasp-lang/wasp/pull/3414))
- Wasp now reports better errors for invalid `package.json` or `tsconfig.json` files. ([#3262](https://github.com/wasp-lang/wasp/pull/3262))
- Wasp returns a proper exit code when using the `-h,--help` flag with `wasp build start`, `wasp start db`, and `wasp new`. ([#3440](https://github.com/wasp-lang/wasp/pull/3440))

## 0.19.1

### 🐞 Bug fixes

- Fixed logic for getting Railway service domains in `wasp deploy railway` with Railway CLI 4.11.2 and greater. ([#3454](https://github.com/wasp-lang/wasp/pull/3454))

### 🔧 Small improvements

- `wasp build start` now shows an error if you forget to specify any environment variables ([#3412](https://github.com/wasp-lang/wasp/pull/3412))

## 0.19.0

### ⚠️ Breaking Changes

Remember to check out the [migration guide](https://wasp.sh/docs/migration-guides/migrate-from-0-18-to-0-19) for step-by-step documentation on how to upgrade.

- Wasp now requires your project's `package.json` to contain `"workspaces": [".wasp/build/*", ".wasp/out/*"]`. ([#3159](https://github.com/wasp-lang/wasp/pull/3159))
- The type of `config.allowedCORSOrigins` (from `wasp/server`) was changed from `string | string[]` to `(string | RegExp)[]`.

### 🎉 New Features

- Wasp now uses npm workspaces to manage our generated code. This makes our dependency system more reliable, improves install performance and reduces the size of each project on disk. ([#3159](https://github.com/wasp-lang/wasp/pull/3159))
- You can now specify which PostgreSQL image to use in `wasp start db` with the `--db-image` argument. ([#3182](https://github.com/wasp-lang/wasp/pull/3182))
- You can now specify a custom volume mount path for the development database with the `--db-volume-mount-path` option in `wasp start db`. ([#3362](https://github.com/wasp-lang/wasp/pull/3362))
- You can now specify which PostgreSQL image to use in `wasp deploy railway` with the `--db-image` argument. ([#3184](https://github.com/wasp-lang/wasp/pull/3184))
- You can now specify which PostgreSQL image to use in `wasp deploy fly` with the `--db-image` argument. ([#3187](https://github.com/wasp-lang/wasp/pull/3187))
- It's now simpler to extend our default CORS rules. ([#3339](https://github.com/wasp-lang/wasp/pull/3339))

### 🐞 Bug fixes

- Fixed a type error in the generated server app when `process.env.NODE_ENV` is also declared by another dependency in the project. ([#3189](https://github.com/wasp-lang/wasp/pull/3189))
- Fixed an incompatibility between `wasp deploy fly` and Fly CLI v0.3.214. ([#3372](https://github.com/wasp-lang/wasp/pull/3372))
- Raised the internal requirement of Tailwind CSS from `^3.2.7` to `^3.4.17` to ensure compatibility with ESM config files. ([#3380](https://github.com/wasp-lang/wasp/issues/3380))
- Fixed an error with routing when serving the client from a subpath in a domain. ([#3322](https://github.com/wasp-lang/wasp/pull/3322))
- Fixed an error with CORS when serving the client from a subpath in a domain. ([#3339](https://github.com/wasp-lang/wasp/pull/3339))

### 🔧 Small improvements

- Creating a new OpenSaaS project is now much faster (around 20x faster in our testing!). ([#3196](https://github.com/wasp-lang/wasp/pull/3196))
- In development mode, Wasp displays a helpful message when navigating to the backend port, pointing you to your app's main URL. ([#3213](https://github.com/wasp-lang/wasp/pull/3213))

### 📖 Documentation

- Updated Tailwind CSS installation command in docs from exact version `3.2.7` to `3` (latest v3) to ensure compatibility with Wasp 0.18.0+ ESM config files. ([#3377](https://github.com/wasp-lang/wasp/issues/3377))
- Added note for SMTP ports being blocked by some hosting providers (by @Vickram-T-G). ([#3109](https://github.com/wasp-lang/wasp/pull/3109))
- Added documentation on how to setup the Chrome DevTools workspace mapping with Wasp (by @0xTaneja). ([#3103](https://github.com/wasp-lang/wasp/pull/3103))
- Updated GitHub social login docs to use GitHub apps over OAuth apps per GitHub recommendation. ([#3277](https://github.com/wasp-lang/wasp/issues/3277))

### 🧩 Other changes

- Wasp's `kitchen-sink` application has been moved to the public examples (`examples/`) directory in our repo. ([#3085](https://github.com/wasp-lang/wasp/pull/3197))

## 0.18.2

### 🐞 Bug fixes

- Wasp dev database (`wasp start db`) now uses a pinned PostgreSQL version (`postgres:18`) with the correct volume mount path. ([#3323](https://github.com/wasp-lang/wasp/pull/3323))

## 0.18.1

### 🐞 Bug fixes

- Wasp now pins `@tanstack/react-query` to a patch version instead of a minor version to prevent future package releases from affecting Wasp. ([#3264](https://github.com/wasp-lang/wasp/pull/3264))

## 0.18.0

### ⚠️ Breaking Changes

- Wasp now requires Node.js version to be >=v22.12. [#2915](https://github.com/wasp-lang/wasp/pull/2915)
- Wasp now uses ECMAScript Modules (ESM) instead of CommonJS (CJS) for Tailwind configuration files. ([#2998](https://github.com/wasp-lang/wasp/pull/2998))
- Wasp now uses Vite 7. [#2914](https://github.com/wasp-lang/wasp/pull/2914)
- Using Wasp Deploy for Railway now requires Railway CLI version 4.6.3 or greater. ([#3113](https://github.com/wasp-lang/wasp/pull/3113))

### 🎉 New Features

- New command: `wasp build start`. Lets you run your built Wasp app locally, just like in production. If required environment variables are missing, the command will show errors—helping you confirm which env vars you'll need to set in production. [#2796](https://github.com/wasp-lang/wasp/pull/2796)

### 🐞 Bug fixes

- Wasp now correctly parses JSON env variables. ([#2849](https://github.com/wasp-lang/wasp/pull/2849)) by @genyus
- Bash completion now knows about the `db` command. ([#3100](https://github.com/wasp-lang/wasp/pull/3100))
- Bash completion no longer loops infinitely. ([#3107](https://github.com/wasp-lang/wasp/pull/3107)) by @Vickram-T-G
- The `EmailSignupData` type now correctly has the the `email` field istead of the `username` field. ([#3149](https://github.com/wasp-lang/wasp/issues/3149))
- Wasp now explicitly gives users access to its React Query version. ([#3158](https://github.com/wasp-lang/wasp/pull/3158))

### 🔧 Small improvements

- Support for Prisma schemas annotated with [leading triple-slash documentation comments](https://www.prisma.io/docs/orm/prisma-schema/overview#comments). ([#2949](https://github.com/wasp-lang/wasp/pull/2949))
- Wasp no longer uses Stitches for Auth UI components, reducing bundle size and improving performance. ([#3034](https://github.com/wasp-lang/wasp/pull/3034))
- You can now create your project in a specific Railway workspace when using Wasp Deploy with the `--workspace` option. ([#3113](https://github.com/wasp-lang/wasp/pull/3113))
- Better error message when choosing a template that doesn't exist. ([#2992](https://github.com/wasp-lang/wasp/pull/2992))
- Bash completion setup is simplified. ([#3100](https://github.com/wasp-lang/wasp/pull/3100))
- Increased the font size in Auth UI components, preventing automatic zooming on mobile devices. (by @Vickram-T-G) ([#3110](https://github.com/wasp-lang/wasp/pull/3110/files))
- Wasp now allows more flexibility in versions of React Query. ([#3158](https://github.com/wasp-lang/wasp/pull/3158))
- Wasp's React Query version was bumped in order to avoid a bug on their side. ([#3158](https://github.com/wasp-lang/wasp/pull/3158))

### 📖 Documentation

- Added code examples on how to disable Wasp's default auth for custom auth actions. ([#3033](https://github.com/wasp-lang/wasp/pull/3033))

## 0.17.1

### 🐞 Bug fixes

- Fixes parsing of `app.client` and `app.server` options in `main.wasp.ts` ([#2999](https://github.com/wasp-lang/wasp/pull/2999))

## 0.17.0

### ⚠️ Breaking Changes

Follow the [the official migration guide](https://wasp.sh/docs/migration-guides/migrate-from-0-16-to-0-17) to address all the breaking changes. Here's a short overview:

- In the `usernameAndPassword` authentication method, the function `login()` imported from `wasp/client/auth` now accepts an object with `username` and `password` instead of two separate arguments ([#2598](https://github.com/wasp-lang/wasp/pull/2598))
- We've made some improvements to our TypeScript setup that require you to
  update the `tsconfig.json` file. The [migration guide](https://wasp.sh/docs/migration-guides/migrate-from-0-16-to-0-17) will lead you through
  them, but here are all the non-cosmetic ones:
  ```diff
   {
     "compilerOptions": {
       // ...
  +    "moduleDetection": "force",
  +    "isolatedModules": true,
  -    "typeRoots": [ ... ]
     },
   }
  ```
- The types for DOM helpers in tests are now handled with an import in `src/vite-env.d.ts` (instead of overriding `typeRoots` in `tsconfig.json`).
- Wasp will no longer generate `favicon.ico` on compile if there isn't one in the `public` directory. New Wasp projects will start with a default `favicon.ico` in the `public` directory, instead. ([#1979](https://github.com/wasp-lang/wasp/pull/1979)).
- Wasp will no longer automatically add a favicon `<link>` tag to the `index.html`. The `<link>` tag will be included by default in the `main.wasp` for new projects. ([#1979](https://github.com/wasp-lang/wasp/pull/1979)).
- Updated Express to [v5](https://expressjs.com/en/guide/migrating-5.html) ([#2685](https://github.com/wasp-lang/wasp/pull/2685))

### 🎉 New Features

- Added support for one-line deployment with Railway to `wasp deploy` command. ([#2578](https://github.com/wasp-lang/wasp/pull/2578))
- Wasp now includes a `onAfterEmailVerified` auth hook. You can use this hook to run custom logic after a user has verified their email. ([#2602](https://github.com/wasp-lang/wasp/pull/2602))
- Wasp now supports Slack as an auth provider (by @scorpil). ([#2764](https://github.com/wasp-lang/wasp/pull/2764))
- You can now return Prisma `Decimal`s from your Queries and Actions. ([#2701](https://github.com/wasp-lang/wasp/pull/2701))
- Added build-time client env variable validation. ([#2392](https://github.com/wasp-lang/wasp/pull/2392))
- Added `prismaSetupFn` hook to database config to allow users to run custom Prisma setup code. ([#2693](https://github.com/wasp-lang/wasp/pull/2693))

### 🐞 Bug fixes

- Fixes an OAuth logic race condition where a valid session ID was cleared and users would be logged out. ([#2684](https://github.com/wasp-lang/wasp/pull/2684))
- Calling `useAuth()` when the user is not logged in will not fail the request, only return `null` ([#2689](https://github.com/wasp-lang/wasp/pull/2689))
- Fixes a bug where a Prisma file with no models defined would cause the app not to render in the browser. ([#2902](https://github.com/wasp-lang/wasp/pull/2902))
- Fixes Wasp Studio not working in Firefox. ([#2848](https://github.com/wasp-lang/wasp/pull/2848))

### 🔧 Small improvements

- Show a friendlier error when there are no routes defined in the Wasp file. ([#2643](https://github.com/wasp-lang/wasp/pull/2643))
- Modernized our TypeScript support for bundlers. ([#2656](https://github.com/wasp-lang/wasp/pull/2656))
- Added support for jump-to-definition for Wasp symbols. ([#2656](https://github.com/wasp-lang/wasp/pull/2656))
- `userSignupFields` types are now correctly propagated to client auth methods. ([#2641](https://github.com/wasp-lang/wasp/pull/2641))
- The generated server code is now type-checked before building. ([#2778](https://github.com/wasp-lang/wasp/pull/2778))
- App name in `package.json` is now in kebab case (by @0xTaneja) ([#2588](https://github.com/wasp-lang/wasp/pull/2588))
- Improved error handling when `npm` doesn't satisfy the minimum version requirement .([#2549](https://github.com/wasp-lang/wasp/pull/2549))

## 0.16.9

This release fixes two security vulnerabilities. We recommend that you update as soon as possible, and follow the [migration guide](https://wasp.sh/docs/0.16/migration-guide#updating-to-0-16-9), which also covers what to do after you deploy.

### ⚠️ Breaking Changes

- The default `create` and `update` implementations of [Automatic CRUD](https://wasp.sh/docs/0.16/data-model/crud) now only accept the entity's own fields, and respond with a `400` for any other field. To set a relation, pass its foreign key (e.g. `userId: 5` instead of `user: { connect: { id: 5 } }`), or use a custom operation override. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))
- Email verification and password reset links sent before you deploy this version will stop working. Links already expire after 30 minutes, so this only affects users with a recent one, who will have to sign up or request a password reset again. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))

### 🐞 Bug fixes

- Fixed a critical vulnerability where an email verification or password reset token could be exchanged for a session of another user in apps with email auth and an OAuth provider. ([GHSA-xpfx-m9jf-3jp6](https://github.com/wasp-lang/wasp/security/advisories/GHSA-xpfx-m9jf-3jp6))
- Fixed a high severity vulnerability where the default `create` and `update` operations of Automatic CRUD accepted nested writes, so a user could write to related entities and forge a session of another user. ([GHSA-jrgr-h4w3-5jx5](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5))

## 0.16.8

### 🐞 Bug fixes

- Wasp now pins `@tanstack/react-query` to a patch version instead of a minor version to prevent future package releases from affecting Wasp. ([#3264](https://github.com/wasp-lang/wasp/pull/3264))

## 0.16.7

### 🐞 Bug fixes

- Make Wasp work with Node older than 20.19.0 by pinning down the version of `@vitejs/plugin-react` to `4.5.1`. This prevents Vite 7 from being installed and clashing with Node ([2865]https://github.com/wasp-lang/wasp/pull/2865))

## 0.16.6

### 🐞 Bug fixes

- Stops lowercasing user IDs received from OAuth providers.

## 0.16.5

### 🐞 Bug fixes

- Pins down the version of tanstack/react-query to exactly `4.36.1` instead of `^4.29.0`, to avoid the issue with the latest `4.39.0` release that fails to import in Wasp.

## 0.16.4

### 🐞 Bug fixes

- Adds support for the latest version of Fly.io CLI (v0.3.121 or greater) ([#2760](https://github.com/wasp-lang/wasp/pull/2760))

## 0.16.3

### 🎉 New Features and improvements

- Prisma enums are now usable on the client ([#2565](https://github.com/wasp-lang/wasp/pull/2565)).
- Wasp now detects `wasp/server/*` imports on the client ([#2442](https://github.com/wasp-lang/wasp/pull/2442)).
- Bumped the minimum Node version to 20.0.0 ([#2537](https://github.com/wasp-lang/wasp/pull/2537)).

### ⚠️ Breaking Changes

- Wasp TS spec now defines HTTP routes for custom APIs with objects instead of arrays ([#2580](https://github.com/wasp-lang/wasp/pull/2580)).

### 🐞 Bug fixes

- CRUD operations can now have their return types inferred like regular operations ([#2541](https://github.com/wasp-lang/wasp/issues/2541) by @Genyus).
- Adds a default value for `NODE_ENV` to prevent validation errors in rare cases ([#2507](https://github.com/wasp-lang/wasp/pull/2507)).
- Invalid CLI commands now properly return non-zero exit code ([#2522](https://github.com/wasp-lang/wasp/pull/2552)).
- Custom API types have their `res` and `req` types properly defined ([#2569](https://github.com/wasp-lang/wasp/pull/2569)).

### 🔧 Small improvements

- The root server route doesn't return "Hello World" ([#2538](https://github.com/wasp-lang/wasp/pull/2538)).
- Better surface SendGrid errors in the server logs ([##2596](https://github.com/wasp-lang/wasp/pull/2596)).
- Improved the error message when the user has a top level `.wasp` file ([#2418](https://github.com/wasp-lang/wasp/pull/2418) by @komyg).
- Extra validation of dependencies in `package.json` ([#2554](https://github.com/wasp-lang/wasp/pull/2554)).
- Custom values for `theme-color` are now supported ([#2546](https://github.com/wasp-lang/wasp/pull/2546) by @andrsdt).

## 0.16.2

### 🎉 New Features and improvements

- Wasp has got a new https://wasp.sh domain! This migrates the wasp-lang.dev domain mentions to wasp.sh.

## 0.16.1

### 🎉 New Features and improvements

- TypeScript error messages now match the user's directory structure ([#2486](https://github.com/wasp-lang/wasp/pull/2486)).
- Wasp's WSL guide now includes up to date Docker post-installation steps ([#2452](https://github.com/wasp-lang/wasp/pull/2452)).

### Bug fixes

- Session ID is no longer removed when the user logs out from a different tab ([#2075](https://github.com/wasp-lang/wasp/issues/2075)).
- Using operations on the server no longer breaks relative extensionless imports ([#2492](https://github.com/wasp-lang/wasp/issues/2492)).

## 0.16.0

### 🎉 New Features and improvements

#### Env variables validation with Zod

Wasp now uses Zod to validate environment variables, allowing it to fail faster if something is misconfigured. This means you’ll get more relevant error messages when running your app with incorrect env variables.

You can also use Zod to validate your own environment variables. Here’s an example:

```ts
// src/env.ts
import * as z from 'zod'

import { defineEnvValidationSchema } from 'wasp/env'

export const serverEnvValidationSchema = defineEnvValidationSchema(
  z.object({
    STRIPE_API_KEY: z.string({
      required_error: 'STRIPE_API_KEY is required.',
    }),
  })
)

// main.wasp
app myApp {
  ...
  server: {
    envValidationSchema: import { serverEnvValidationSchema } from "@src/env",
  },
}
```

### Deployment docs upgrade

Based on feedback from our Discord community, we’ve revamped our deployment docs to make it simpler to deploy your app to production. We focused on explaining key deployment concepts, regardless of the deployment method you choose. We’ve added guides on hosting Wasp apps on your own servers, for example, how to use Coolify and Caprover for self-hosting. The Env Variables section now includes a comprehensive list of all available Wasp env variables and provides clearer instructions on how to set them up in a deployed app.

Check the updated deployment docs here: https://wasp.sh/docs/deployment/intro

### ⚠️ Breaking Changes

- Renamed and split `deserializeAndSanitizeProviderData` to `getProviderData` and `getProviderDataWithPassword` so it's more explicit if the resulting data will contain the hashed password or not.
- You need to include `react-dom` and `react-router-dom` as deps in your `package.json` file. This ensures `npm` doesn't accidentally install React 19, which is not yet supported by Wasp:
  ```json
  {
    // ...
    "dependencies": {
      // ...
      "react-dom": "^18.2.0",
      "react-router-dom": "^6.26.2"
    }
  }
  ```
- Wasp now internally works with project references, so you'll have to update your `tsconfig.json` (Wasp will validate your `tsconfig.json` and warn you if you forget this). Here are all the properties you must set or change:
  ```json
  {
    "compilerOptions": {
      // ...
      "composite": true,
      "skipLibCheck": true,
      "outDir": ".wasp/out/user"
    },
    "include": ["src"]
  }
  ```

Read more about breaking changes in the migration guide: https://wasp.sh/docs/migration-guides/migrate-from-0-15-to-0-16

### 🐞 Bug fixes

- We fixed Fly deployment using the Wasp CLI where the server app `PORT` was set incorrectly.

### 🔧 Small improvements

- Enabled strict null checks for the Wasp SDK which means that some of the return types are more precise now e.g. you'll need to check if some value is `null` before using it.
- Documentation improvements and fixes.

Big thanks to our community members who contributed to this release! @Bojun-Feng @dabrorius @komyg @NathanaelA @vblazenka @genyus

## 0.15.2

### 🐞 Bug fixes

- Fixed build step for apps that use Wasp's new TS config.

## 0.15.1

### 🐞 Bug fixes

- Server and Client setup props are no longer mandatory when using TS Config.

## 0.15.0

### 🎉 New Features and improvements

#### Write your app config in TypeScript (preview feature)

Wasp 0.15.0 ships a preview feature that lets you define your app in `main.wasp.ts` using TypeScript instead of in `main.wasp` using the Wasp DSL.

So, instead of this:

```c
app TodoApp {
  wasp: {
    version: "^0.15.0"
  },
  title: "TodoApp",
  auth: {
    userEntity: User,
    methods: {
      usernameAndPassword: {}
    },
    onAuthFailedRedirectTo: "/login"
  }
}

route RootRoute { path: "/", to: MainPage }
page MainPage {
  authRequired: true,
  component: import { MainPage } from "@src/MainPage"
}
```

You can now write this:

```typescript
import { App } from "wasp-config";

const app = new App("TodoApp", {
  wasp: {
    version: "^0.15.0",
  },
  title: "TodoApp",
});

app.auth({
  userEntity: "User",
  methods: {
    usernameAndPassword: {},
  },
  onAuthFailedRedirectTo: "/login",
});

const mainPage = app.page("MainPage", {
  authRequired: true,
  component: { import: "MainPage", from: "@src/MainPage" },
});
app.route("RootRoute", { path: "/", to: mainPage });
```

To learn more about this feature and how to activate it, check out the [Wasp TS config docs](https://wasp.sh/docs/general/wasp-ts-config).

### ⚠️ Breaking Changes

There are some breaking changes with React Router 6 which will require you to update your code.
Also, the new version of Prisma may cause breaking changes depending on how you're using it.

Read more about breaking changes in the migration guide: https://wasp.sh/docs/migration-guides/migrate-from-0-14-to-0-15 .

### 🐞 Bug fixes

- Allow setting a custom server URL when deploying to Fly.io. (by @Case-E)
- If the user uses native DB types for the `userEntity`, Wasp will use them correctly.

### 🔧 Small improvements

- Upgrade to the latest Prisma version which makes Wasp faster!
- Upgrade to the latest React Router version which sets us up for some cool new features in the future.
- Enable users to use Mailgun's EU region by setting the `MAILGUN_API_URL` env variable.
- Validate `userEntity` ID field's `@default` attribute.

Community contributions by @Case-E @therumbler

## 0.14.2 (2024-09-09)

Updated GPT models used in Wasp AI to latest models, since 3.5 are getting deprecated.

Default model used is now 4o (instead of old 4 + 3.5-turbo combo).

## 0.14.1 (2024-08-26)

### 🎉 New Features

- Wasp now supports `onBeforeLogin` and `onAfterLogin` auth hooks! You can use these hooks to run custom logic before and after a user logs in. For example, you can use the `onBeforeLogin` hook to check if the user is allowed to log in.
- OAuth refresh tokens are here. If the OAuth provider supports refresh tokens, you'll be able to use them to refresh the access token when it expires. This is useful for using OAuth provider APIs in the background e.g. accessing user's calendar events.

### ⚠️ Breaking Changes

- To make the API consistent across different auth hooks, we change how the `onBeforeOAuthRedirect` hook receives the `uniqueRequestId` value to `oauth.uniqueRequestId`.

### 🐞 Bug fixes

- Prisma file parser now allows using empty arrays as default values.

### 🔧 Small improvements

- Replace `oslo/password` with directly using `@node-rs/argon2`
- We now use `websocket` transport for the WebSocket client to avoid issues when deploying the server behind a load balancer.

Community contributions by @rubyisrust @santolucito @sezercik @LLxD!

## 0.14.0 (2024-07-17)

### 🎉 New Features

- Simplified Auth User API: Introduced a simpler API for accessing user auth fields (for example `username`, `email`, `isEmailVerified`) directly on the `user` object, eliminating the need for helper functions.
- Improved the API for calling Operations (Queries and Actions) directly on both the client and the server.
- Improved API for calling Operations (Queries and Actions) directly.
- Auth Hooks: you can now hook into the auth process with `onBeforeSignup`, `onAfterSignup` hooks. You can also modify the OAuth redirect URL with `onBeforeOAuthRedirect` hook.

  ```wasp
  app myApp {
    ...
    auth: {
      onBeforeSignup: import { onBeforeSignup } from "...",
      onAfterSignup: import { onAfterSignup } from "...",
      onBeforeOAuthRedirect: import { onBeforeOAuthRedirect } from "...",
    },
  }
  ```

- Auth: you can now use Discord as a social auth provider (by @wardbox)
- Using the Prisma Schema file directly: define your database schema in the `schema.prisma` file and Wasp will use it to generate the database schema and Prisma client code.
- Added the `wasp db reset` command for resetting the database.

### ⚠️ Breaking Changes & Migration Guide

#### New `tsconfig.json` file

Wasp 0.14.0 requires some changes to your `tsconfig.json` file.
Visit the [migration guide](https://wasp.sh/docs/migrate-from-0-13-to-0-14#bump-the-version-and-update-tsconfigjson) for details.

#### Strict options when building the `wasp` package

The `wasp` package is now built with `strictBindCallApply`, `alwaysStrict`, `noImplicitThis`, and `strictFunctionTypes`.
This is a breaking change only if you have manually set your `tsconfig.json`'s `strict` field to `false` and are relying on it being more permissive.
To fix the errors, enable the options listed above and make sure your code type checks.

This quirk is only temporary. You'll soon be able to use any `tsconfig.json` options you want.
Track this issue for progress: https://github.com/wasp-lang/wasp/issues/1827

#### Directly calling Queries on the client

You can now call Queries directly from the client without dealing with
`queryCacheKey`s. Wasp takes care of it under the hood:

Now:

```typescript
const doneTasks = await getTasks({ isDone: true });
```

Before:

```typescript
const doneTasks = await getTasks(getTasks.queryCacheKey, { isDone: true });
```

#### Accessing `AuthUser` data

We had to make a couple of breaking changes to reach the new simpler Auth API:

1. You don't need to use `getUsername` to access the username:

   - Before: Used `getUsername` to access the username.
   - After: Directly use `user.identities.username?.id`.

2. You don't need to use `getEmail` to access the email:

   - Before: Used `getEmail` to access the email.
   - After: Directly use `user.identities.email?.id`.

3. Better API for accessing `providerData`:

   - Before: Required complex logic to access typed provider data.
   - After: Directly use `user.identities.<provider>.<value>` for typed access.

4. Better API for accessing `getFirstProviderUserId`:

   - Before: Used `getFirstProviderUserId(user)` to get the ID.
   - After: Use `user.getFirstProviderUserId()` directly on the user object.

5. You don't need to use `findUserIdentity` any more:
   - Before: Relied on `findUserIdentity` to check which user identity exists.
   - After: Directly check `user.identities.<provider>` existence.

These changes improve code readability and lower the complexity of accessing user's auth fields. Follow the [detailed migration steps to update your project to 0.14.0](https://wasp.sh/docs/migrate-from-0-13-to-0-14).

#### Using the Prisma Schema file

Wasp now uses the `schema.prisma` file to generate the database schema and Prisma client code. This means that you should move your database schema from the `main.wasp` file to the `schema.prisma` file.

This means that this entity in `main.wasp`:

```wasp
entity Task {=psl
  id          Int @id @default(autoincrement())
  description String
  isDone      Boolean
  userId      Int
  user        User @relation(fields: [userId], references: [id])
psl=}
```

will move to the `schema.prisma` file:

```prisma
model Task {
  id          Int @id @default(autoincrement())
  description String
  isDone      Boolean
  userId      Int
  user        User @relation(fields: [userId], references: [id])
}
```

Read more about the migration steps in the [migration guide](https://wasp.sh/docs/migrate-from-0-13-to-0-14#migrate-to-the-new-schemaprisma-file).

### Note on Auth Helper Functions (`getUsername`, `getEmail` etc.)

These changes only apply to getting auth fields from the `user` object you receive from Wasp, for example in the `authRequired` enabled pages or `context.user` on the server. If you are fetching the user and auth fields with your own queries, you _can_ keep using most of the helpers. Read more [about using the auth helpers](https://wasp.sh/docs/auth/entities#including-the-user-with-other-entities).

### 🐞 Bug fixes

- Updated the `tsconfig.json` to make sure IDEs don't underline `import.meta.env` when users use client env vars.
- Fixed `netlify.toml` to include the correct build path for the client app.
- Fixed the client router to ensure that user defined routes don't override Wasp defined routes by moving the user defined routes to the end of the route list.
- Fixed the CRUD client helpers to accept the same params as the `useQuery` and `useAction` hooks.

### 🔧 Small improvements

- Improved the default loading spinner while waiting for the user to be fetched.
- Hided Prisma update message to avoid confusion since users shouldn't update Prisma by themselves.
- When an unknown OAuth error happens, Wasp now logs the error on the server to help with debugging.
- Improved default gitignore to more tightly target dotenv files and to allow for example dotenv files and .env.client.
- Improved the type signature of client auth helpers (e.g. `getEmail`) to make them accept the minimal required user object.
- Improved the documentation and added extra TypeScript content.
- Improved RPC type inference.

## 0.13.2 (2024-04-11)

### 🐞 Bug fixes

- Fixed problems with Wasp's type inference in projects created using Wasp 0.13.1.

## 0.13.1 (2024-04-04)

### 🐞 Bug fixes

- Vite HMR now works correctly with Wasp's new project structure (no more full-page reloads).
- Keycloak UI helpers are now correctly exported.

### 🔧 Small improvements

- Improved how IDE auto-imports symbols from the `wasp` package. If you have an existing project, add these lines to your `tsconfig.json` to getter better IDE support:

  ```
  {
    "compilerOptions" {
      "target": "esnext",
      "moduleResolution": "bundler",
      // ...
    }
    // ...
  }
  ```

## 0.13.0 (2024-03-18)

### ⚠️ Breaking changes

Wasp 0.13.0 switches away from using Passport for our OAuth providers in favor of [Arctic](https://arctic.js.org/) from the [Lucia](https://lucia-auth.com/) ecosystem. This change simplifies the codebase and makes it easier to add new OAuth providers in the future.

This however, means that there are breaking changes in the way you define OAuth providers in your Wasp project.

Read the migration guide at https://wasp.sh/docs/migrate-from-0-12-to-0-13 for more details.

### 🎉 New features

- Wasp adds support for Keycloak as an OAuth provider.
- Wasp now supports defining the `WASP_SERVER_URL` environment variable and exposes it as `serverUrl` in the server config which can be imported from `wasp/server`.

### 🐞 Bug fixes

- Projects that import `wasp/auth/types` no longer fail when building the web app.
- Wasp now displays OAuth related errors in the browser instead of redirecting to the login page.

### 🔧 Small improvements

- Wasp uses Oslo for handling JWTs.

## 0.12.3 (2024-03-01)

### 🎉 New features

- Wasp AI switched from GPT 3.5 Turbo 0613 to GPT 3.5 Turbo 0125, which gives it bigger context, ensuring generation doesn't fail for bigger apps, while also being cheaper.

## 0.12.2 (2024-02-29)

### 🐞 Bug fixes

- We were adding Crypto polyfill even when not needed (when node > 18), which was then causing an error. Now polyfill is added only if needed.

## 0.12.1 (2024-02-27)

### 🐞 Bug fixes

- Reverted Wasp AI to using GPT3.5-Turbo-0613 instead of new GPT3.5-Turbo-0125 since 0125 would often return code that is missing newlines.

## 0.12.0 (2024-02-27)

This is a big update, introducing major changes that span the entirety of Wasp, specifically the new project structure and new Auth.

### ⚠️ Breaking changes

If your project is using an older version of Wasp, you will want to check out the detailed migration instructions at https://wasp.sh/docs/migrate-from-0-11-to-0-12 .

#### New project structure

The output of `wasp new myProject` before 0.12.0:

```
.
├── .gitignore
├── main.wasp
├── src
│   ├── client
│   │   ├── Main.css
│   │   ├── MainPage.jsx
│   │   ├── react-app-env.d.ts
│   │   ├── tsconfig.json
│   │   └── waspLogo.png
│   ├── server
│   │   └── tsconfig.json
│   ├── shared
│   │   └── tsconfig.json
│   └── .waspignore
└── .wasproot
```

The output of `wasp new myProject` with 0.12.0:

```
.
├── .gitignore
├── main.wasp
├── package.json
├── public
│   └── .gitkeep
├── src
│   ├── Main.css
│   ├── MainPage.jsx
│   ├── queries.ts
│   ├── vite-env.d.ts
│   ├── .waspignore
│   └── waspLogo.png
├── tsconfig.json
├── vite.config.ts
└── .wasproot
```

The main differences are:

- Your project now has a `package.json` file.
- `tsconfig.json`, `vite.config.ts`, and `public/` moved to the top dir.
- The server/client code separation is no longer necessary. You can now organize your code however you want, as long as it's inside the `src/` directory.
- All external imports in your Wasp file now must have paths starting with `@src` (e.g., `import foo from '@src/MainPage.jsx'`). The paths can no longer start with `@server` or `@client`.

#### New Auth

Before 0.12.0, authentication in Wasp was based on the `User` model which the developer needed to set up properly and take care of the auth fields like `email` or `password`.

With 0.12.0, authentication is based on the auth models which are automatically set up by Wasp. You don't need to take care of the auth fields anymore, be it by adding them to the `User` model or by adding whole new entities like `SocialLogin`.

The `User` model is now just a business logic model and you use it for storing the data that is relevant for your app.

In the background, Wasp is now using [Lucia](https://github.com/lucia-auth/lucia) as the core auth library.

#### Naming requirements

Operation (i.e., Queries and Actions) and Job names in `.wasp` files must now begin with a lowercase letter: `query getTasks {...}`, `job sendReport {...}`.

Entity names in `.wasp` files must now begin with an uppercase letter: `entity Foo {...}`.

##### Regression Notes

- Multiple auth methods per single user are not allowed anymore (while before a user could first sign up with a social account and then add email/pass to it).
- Auth field customization is no longer possible using the `_waspCustomValidations` on the `User` entity.
  These are both temporary regressions and will be replaced with better mechanisms in the future.

### 🎉 [New Feature] Wasp now works with any Node version >= 18

So far, Wasp required a specific Node version that is compatible with the latest LTS Node (lately that was 18).

We relaxed that constraint so it now works with any Node version equal to or newer than the oldest LTS version that Wasp supports, meaning that now Wasp works with any Node version >= 18.

### 🎉 [New Feature] Wasp AI in the CLI (`wasp new:ai`)

While so far it was available only through the https://usemage.ai , Wasp AI is now also available via the `wasp` CLI, enabling you to create a new Wasp app from nothing more than a title and a short description.

You can run it by picking AI as an option in the `wasp new` wizard, or via `wasp new:ai` which allows you to provide all the details via the command line (useful for more programmatic usage).

You need to provide your own OpenAI API token, but that also means you can choose which model to use for the code generation: e.g. you can use GPT-4 all the way, instead of the default GPT-4 + GPT-3 combo that https://usemage.ai uses.

### 🎉 [New Feature] New template: Open Saas

Wasp now comes with a new template for kickstarting your apps, specifically SaaS apps: https://opensaas.sh/ .

This is the richest template for Wasp so far, with features like Stripe integration, admin dashboard, file uploading, blog (Astro), ...

You can choose it from the `wasp new`'s wizard.

---

## 0.11.8

### 🎉 [New Feature] Serving the Client From a Subdirectory

You can now serve the client from a subdirectory. This is useful if you want to serve the client from a subdirectory of your domain, e.g. `https://example.com/my-app/`.

To do this, you need to add the `client.baseDir` property to your `.wasp` file:

```wasp
app todoApp {
  // ...
  client: {
    baseDir: "/my-app",
  },
}
```

### 🐞 Bug fixes / 🔧 small improvements

- Changed the minimum number of machines that a server app is using when deployed to Fly.io from 0 to 1. This prevents the server app from shutting down when there are no requests to it. There might be some other work that the server is doing e.g. running periodic Jobs or sending e-mails, so we want to make sure that the server is always running.
- Fixes a bug where copying of migrations dir failed due to a missing `migrations` dir.
- Fixes a regression where a missing DB on the DB server would prevent project from running. Now, Wasp will tolerate the missing DB error and rely on Prisma to create the DB for you (like before).
- Fixes an issue on Linux where running Prisma migration command fails when a project has a path that has spaces in it.

---

## 0.11.7

### 🐞 Bug fixes / 🔧 small improvements

- Fixed a bug with Prisma which prevent connections via SSL with our versions of Alpine and OpenSSL. We upgraded to the latest Prisma 4.X.X which fixes this issue.

---

## 0.11.6

### 🎉 [New Feature] Enable Customising the Vite Config

You can now customise the Vite config for your client app. This allows you to add plugins, change the dev server settings and more.

By adding a `vite.config.ts` or `vite.config.js` to your `client` directory, you can customise the Vite config. For example, you change the dev server behaviour
not to open the browser automatically:

```ts
import { defineConfig } from "vite";

export default defineConfig({
  server: {
    open: false,
  },
});
```

⚠️ Be careful when changing the dev server port, you'll need to update the `WASP_WEB_CLIENT_URL` env var in your `.env.server` file.

### 🚧 [Experimental Feature] Wasp Studio

Running `wasp studio` in the root of your project starts Wasp Studio which visualises your application and shows you the relationships between pieces of your app. It is an experimental feature which is not yet fully ready, but we are working on it and will be adding more features to it in the future.

## 0.11.5

### 🐞 Bug fixes / 🔧 small improvements

- Fixed a bug in Auth UI imports that prevented users from using the social login buttons.

## 0.11.4

### 🎉 [New Feature] Signup Fields Customization

We added an API for extending the default signup form with custom fields. This allows you to add fields like `age`, `address`, etc. to your signup form.

You first need to define the `auth.signup.additionalFields` property in your `.wasp` file:

```wasp
app crudTesting {
  // ...
  auth: {
    userEntity: User,
    methods: {
      usernameAndPassword: {},
    },
    onAuthFailedRedirectTo: "/login",
    signup: {
      additionalFields: import { fields } from "@server/auth.js",
    },
  },
}
```

Then, you need to define the `fields` object in your `auth.js` file:

```js
import { defineAdditionalSignupFields } from "@wasp/auth/index.js";

export const fields = defineAdditionalSignupFields({
  address: (data) => {
    // Validate the address field
    if (typeof data.address !== "string") {
      throw new Error("Address is required.");
    }
    if (data.address.length < 10) {
      throw new Error("Address must be at least 10 characters long.");
    }
    // Return the address field
    return data.address;
  },
});
```

Finally, you can extend the `SignupForm` component on the client:

```jsx
import { SignupForm } from "@wasp/auth/forms/Signup";

export const SignupPage = () => {
  return (
    <div className="container">
      <main>
        <h1>Signup</h1>
        <SignupForm
          additionalFields={[
            {
              name: "address",
              label: "Address",
              type: "input",
              validations: {
                required: "Address is required",
              },
            },
          ]}
        />
      </main>
    </div>
  );
};
```

### 🎉 [New Feature] Support for PostgreSQL Extensions

Wasp now supports PostgreSQL extensions! You can enable them in your `main.wasp` file:

```wasp
app todoApp {
  // ...
  db: {
    system: PostgreSQL,
    prisma: {
      clientPreviewFeatures: ["postgresqlExtensions"],
      dbExtensions: [{
        name: "pgvector",
        // map: "vector", (optional)
        // schema: "public", (optional)
        // version: "0.1.0", (optiona)
      }]
    }
  }
}
```

This will add the necessary Prisma configuration to your `schema.prisma` file. Keep in mind that your database needs to support the extension you want to use. For example, if you want to use the `pgvector` extension, you need to install it in your database first.

### 🎉 [New Feature] Added Typescript support for Jobs

Now you can type your async jobs better and receive all the benefits of Typescript. When you define a job, Wasp will generate a generic type which you can use to type your job function:

```wasp
job simplePrintJob {
  executor: PgBoss,
  perform: {
    fn: import { simplePrint } from "@server/jobs.js",
  },
  entities: [Task]
}
```

```typescript
import { SimplePrintJob } from "@wasp/jobs/simplePrintJob";
import { Task } from "@wasp/entities";

export const simplePrint: SimplePrintJob<
  { name: string },
  { tasks: Task[] }
> = async (args, context) => {
  //        👆 args are typed e.g. { name: string }
  //                👆 context is typed e.g. { entitites: { Task: ... } }
  const tasks = await context.entities.Task.findMany({});
  return {
    tasks,
  };
};
```

When you use the job, you can pass the arguments and receive the result with the correct types:

```typescript
import { simplePrintJob } from "@wasp/jobs/simplePrintJob.js";

...
const job = await simplePrintJob.submit({ name: "John" })
...
const result = await result.pgBoss.details()
//      👆 result is typed e.g. { tasks: Task[] }
```

## 0.11.3

### 🎉 [New Feature] Type-safe links

Wasp now offers a way to link to pages in your app in a type-safe way. This means that you can't accidentally link to a page that doesn't exist, or pass the wrong arguments to a page.

After you defined your routes:

```wasp
route TaskRoute { path: "/task/:id", to: TaskPage }
```

You can get the benefits of type-safe links by using the `Link` component from `@wasp/router`:

```jsx
import { Link } from '@wasp/router'

export const TaskList = () => {
  // ...

  return (
    <div>
      {tasks.map((task) => (
        <Link
          key={task.id}
          to="/task/:id"
      {/* 👆 You must provide a valid path here */}
          params={{ id: task.id }}>
      {/* 👆 All the params must be correctly passed in */}
          {task.description}
        </Link>
      ))}
    </div>
  )
}
```

You can also get all the pages in your app with the `routes` object:

```jsx
import { routes } from "@wasp/router";

const linkToTask = routes.TaskRoute({ params: { id: 1 } });
```

### 🐞 Bug fixes

- Fixes API types exports for TypeScript users.
- Default .gitignore that comes with new Wasp project (`wasp new`) is now more aggressive when ignoring .env files, ensuring they don't get committed by accident (wrong name, wrong location, ...).

## 0.11.2

### 🎉 [New Feature] waspls Code Scaffolding

When an external import is missing its implementation, waspls now offers a Code Action to quickly scaffold the missing JavaScript or TypeScript function:

```wasp
query getTasks {
  fn: import { getTasks } from "@server/queries.js",
  //  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  //  ERROR: `getTasks` is not exported from `src/server/queries.ts`
  entities: [Task],
}
```

Using the code action (pressing <kbd>Ctrl</kbd> + <kbd>.</kbd> or clicking the lightbulb 💡 icon in VSCode) will add the following code to `src/server/queries.ts`:

```ts
import { GetTasks } from '@wasp/queries/types'

import GetTasksInput = void
import GetTasksOutput = void

export const getTasks: GetTasks<GetTasksInput, GetTasksOutput> = async (args, context) => {
  // Implementation goes here
}
```

### 🐞 Bug fixes / 🔧 small improvements

- Wasp copied over the `.env.server` instead of `.env.client` to the client app `.env` file. This prevented using the `.env.client` file in the client app.
- waspls thought that importing `"@client/file.jsx"` could mean `"@client/file.tsx"`, which could hide some missing import diagnostics and cause go-to definition to jump to the wrong file.

## 0.11.1

### 🎉 [New feature] Prisma client preview flags

Wasp now allows you to enable desired `previewFeatures` for the Prisma client:

```
app MyApp {
  title: "My app",
  // ...
  db: {
    // ...
    prisma: {
      clientPreviewFeatures: ["extendedWhereUnique"]
    }
  }
}
```

Read all about Prisma preview features in [the official docs](https://www.prisma.io/docs/concepts/components/preview-features/client-preview-features).

## v0.11.0

### 🎉 Big new features 🎉

- Automatic CRUD backend generation
- Public folder support
- Type safe WebSocket support
- Go to definition for imports in Wasp file

Check below for details on each of them!

### ⚠️ Breaking changes

- Wasp's **signup action** `import signup from '@wasp/auth/signup` now accepts only the user entity fields relevant to the auth process (e.g. `username` and `password`).
  This ensures no unexpected data can be inserted into the database during signup, but it also means you can't any more set any user entity fields via signup action (e.g. `age` or `address`).
  Instead, those should be set in the separate step after signup, or via a custom signup action of your own.
- Wasp now uses **React 18**! Check the following upgrade guide for details: https://react.dev/blog/2022/03/08/react-18-upgrade-guide .
  The most obvious difference you might notice is that your `useEffect` hooks run twice on component mount.
  This is due to the React 18's StrictMode, and it happens only during development, so it doesn't change the behaviour of your app in production.
  For more details on StrictMode, check https://react.dev/reference/react/StrictMode .
- Updated most of the npm dependencies that Wasp app is generated with (e.g. axios), so you will also need to update those that both you and Wasp use.
  Wasp will inform you about this with a warning/error message during compilation so just follow instructions.

### 🎉 [New feature] Public directory support

Wasp now supports a `public` directory in the `client` directory!

```
main.wasp
src/
├── client/
|   ├── public/  # <-- NEW!
|   |   ├── favicon.ico
|   |   └── robots.txt
|   └── ...
└── ...
```

All the files in this directory will be copied as they are to the `public` directory in the build folder.
This is useful for adding static assets to your project, like favicons, robots.txt, etc.

### 🎉 [New feature] Type safe WebSocket support

Wasp now supports WebSockets! This will allow you to have a persistent, realtime connection between your client and server, which is great for chat apps, games, and more.
What's more, Wasp's WebSockets support full-stack type safety, so you can be sure that your client and server are communicating with strongly typed events.

Enable WebSockets in your project by adding the following to your `main.wasp` file:

```
app todoApp {
  // ...

  webSocket: {
    fn: import { webSocketFn } from "@server/webSocket.js",
    autoConnect: true, // optional, default: true
  },
}
```

Then implement it on the server with optional types:

```typescript
import type { WebSocketDefinition } from "@wasp/webSocket";

export const webSocketFn: WebSocketFn = (io, context) => {
  io.on("connection", (socket) => {
    // ...
  });
};

type WebSocketFn = WebSocketDefinition<
  ClientToServerEvents,
  ServerToClientEvents
>;

interface ServerToClientEvents {
  chatMessage: (msg: { id: string; username: string; text: string }) => void;
}

interface ClientToServerEvents {
  chatMessage: (msg: string) => void;
}
```

And use it on the client with automatic type inference:

```typescript
import React, { useState } from "react";
import {
  useSocket,
  useSocketListener,
  ServerToClientPayload,
} from "@wasp/webSocket";

export const ChatPage = () => {
  const [messageText, setMessageText] = useState<
    // We are using a helper type to get the payload type for the "chatMessage" event.
    ClientToServerPayload<"chatMessage">
  >("");
  const [messages, setMessages] = useState<
    ServerToClientPayload<"chatMessage">[]
  >([]);
  // The "socket" instance is typed with the types you defined on the server.
  const { socket, isConnected } = useSocket();

  // This is a type-safe event handler: "chatMessage" event and its payload type
  // are defined on the server.
  useSocketListener("chatMessage", logMessage);

  function logMessage(msg: ServerToClientPayload<"chatMessage">) {
    setMessages((priorMessages) => [msg, ...priorMessages]);
  }

  function handleSubmit(e: React.FormEvent<HTMLFormElement>) {
    e.preventDefault();
    // This is a type-safe event emitter: "chatMessage" event and its payload type
    // are defined on the server.
    socket.emit("chatMessage", messageText);
    // ...
  }

  // ...
};
```

### 🎉 [New feature] Automatic CRUD backend generation

You can tell Wasp to automatically generate server-side logic (Queries and Actions) for creating, reading, updating, and deleting a specific entity. As you change that entity, Wasp automatically regenerates the backend logic.

Example of a `Task` entity with automatic CRUD:

```
crud Tasks {
  entity: Task,
  operations: {
    getAll: {
      isPublic: true, // by default only logged in users can perform operations
    },
    get: {},
    create: {
      overrideFn: import { createTask } from "@server/tasks.js",
    },
    update: {},
    delete: {},
  },
}
```

This gives us the following operations: `getAll`, `get`, `create`, `update` and `delete`, which we can use in our client like this:

```typescript
import { Tasks } from "@wasp/crud/Tasks";
import { useState } from "react";

export const MainPage = () => {
  const { data: tasks, isLoading, error } = Tasks.getAll.useQuery();
  const createTask = Tasks.create.useAction();
  // ...

  function handleCreateTask() {
    createTask({ description: taskDescription, isDone: false });
    setTaskDescription("");
  }

  // ...
};
```

### 🎉 [New feature] IDE tooling improvements

#### Go to definition from wasp file + detection of invalid imports

```
query getRecipes {
  fn: import { getRecipes } from "@server/recipe.js",  // <- You can now click on this import!
  entities: [Recipe],
}
```

Wasp language server just got smarter regarding imports in wasp file!

1. If there is no file to which import points, error is reported.
2. If file doesn't contain symbol that we are importing, error is reported.
3. Clicking on import statement now takes you to the code that is being imported.

We have more ideas in this direction on the way though!
A bit of a sneak peek of what is coming soon: if Wasp recognizes file / symbol is missing, it will offer to scaffold the code for you!

#### Autocompletion for dictionary keys

```
app RecipeApp {
  title: "My Recipes",
  wasp: { version: "^0.10.0" },
  auth: {
    methods: { usernameAndPassword: {} },
    █       // <- your cursor
  }
}
```

As per popular request, Wasp language server now recognizes when you are in dictionary and will offer possible key values for autocompletion!
For instance, in the code example above, it will offer completions such as `onAuthFailedRedirectTo`, `userEntity`, ... .
It will also show their types.

### 🐞 Bug fixes / 🔧 small improvements

- Wasp now uses TypeScript to ensure all payloads sent to or from operations (queries and actions) are serializable.
- Wasp starter templates now show description.
- Wasp CLI now correctly exits with exit code 1 after compiler bug crash.
- Added extra type info to middleware customization fn.
- Upgraded most of the dependencies (with react-router and prisma upgrades coming soon).
- Wasp CLI now always shows a nice error message when database is not accessible.
- We now ensure that User entity's username field must have `unique` attribute.
- Improved how Wasp CLI detects wrong/missing node + the error message it prints.

## v0.10.6

### Bug fixes

- `wasp deploy fly launch` now supports the latest `flyctl launch` toml file for the web client (which changed their default structure and port).

### More `wasp deploy fly` options

`wasp deploy fly` now supports a `--org` option, as well as setting secrets during `launch`.

## v0.10.5

### Bug fixes

- Wasp CLI will now forward error exit codes. This will help when used in scripted contexts.
- Wasp now renders only the first route that matches the current path in the browser.

### Express middleware customization

We now offer the ability to customize Express middleware:

- globally (impacting all actions, queries, and apis by default)
- on a per-api basis
- on a per-path basis (groups of apis)

### Interactive new project creation

We now offer an interactive way to create a new project. You can run `wasp new` and follow the prompts to create a new project. This is the recommended way to create a new project. It will ask you for the project name and to choose one of the starter templates.

## v0.10.4

### Bug fixes

- Adds missing import for HttpError which prevent auth from working properly.

## v0.10.3

- Fixed a bug with circular imports in JS code which prevented database seeding from working properly.

## v0.10.2

### Bug fixes

- Fixed a bug where JS arrays weren't generated properly from Haskell code which caused issues with oAuth, operations and cache invalidation.

## v0.10.1

### Bug fixes

- Fixed several TypeScript errors preventing the frontend build

## v0.10.0

### Breaking changes

- We changed `LoginForm` and `SignupForm` to use a named export instead of a default export, this means you must use them like this:
  - `import { LoginForm } from '@wasp/auth/forms/Login'`
  - `import { SignupForm } from '@wasp/auth/Signup'`
- We changed some of the extensions on Wasp-provided imports from `.js` to `.ts`. For example `useAuth.js` is now `useAuth.ts`. Therefore, you should import them like this: `import useAuth from '@wasp/auth/useAuth'` (without the `.js` extension). Some other affected imports are `@wasp/auth/login.js`, `@wasp/auth/logout.js`, and similar.
- We changed the type arguments for `useQuery` and `useAction` hooks. They now take two arguments (the `Error` type argument was removed):
  - `Input` - This type argument specifies the type for the **request's payload**.
  - `Output` - This type argument specifies the type for the **resposne's payload**.

### Full-stack type safety for Operations

Frontend code can now infer correct payload/response types for Queries and Actions from their definitions on the server.

Define a Query on the server:

```typescript
export const getTask: GetTaskInfo<Pick<Task, "id">, Task> = async (
  { id },
  context,
) => {
  // ...
};
```

Get properly typed functions and data on the frontend:

```typescript
import { useQuery } from "@wasp/queries";
// Wasp knows the type of `getTask` thanks to your backend definition.
import getTask from "@wasp/queries/getTask";

export const TaskInfo = () => {
  const {
    // TypeScript knows `task` is a `Task | undefined` thanks to the
    // backend definition.
    data: task,
    // TypeScript knows `isError` is a `boolean`.
    isError,
    // TypeScript knows `error` is of type `Error`.
    error,
    // TypeScript knows the second argument must be a `Pick<Task, "id">` thanks
    // to the backend definition.
  } = useQuery(getTask, { id: 1 });

  if (isError) {
    return (
      <div> Error during fetching tasks: {error.message || "unknown"}</div>
    );
  }

  // TypeScript forces you to perform this check.
  return taskInfo === undefined ? (
    <div>Waiting for info...</div>
  ) : (
    <div>{taskInfo}</div>
  );
};
```

The same feature is available for Actions.

### Payloads compatible with Superjson

Client and the server can now communicate with richer payloads.

Return a Superjson-compatible object from your Operation:

```typescript
type FooInfo = { foos: Foo[]; message: string; queriedAt: Date };

const getFoos: GetFoo<void, FooInfo> = (_args, context) => {
  const foos = context.entities.Foo.findMany();
  return {
    foos,
    message: "Here are some foos!",
    queriedAt: new Date(),
  };
};
```

And seamlessly use it on the frontend:

```typescript
import getfoos from "@wasp/queries/getTask";

const { data } = useQuery(getfoos);
const { foos, message, queriedAt } = data;
// foos: Foo[]
// message: string
// queriedAt: Date
```

### E-mail authentication

You can now use e-mail authentication in your Wasp app! This means that users can sign up and log in using their e-mail address. You get e-mail verification and password reset out of the box.

```c
app MyApp {
  // ...
  auth: {
    // ...
    email: {
        fromField: {
          name: "ToDO App",
          email: "hello@itsme.com"
        },
        emailVerification: {
          getEmailContentFn: import { getVerificationEmailContent } from "@server/auth/email.js",
          clientRoute: EmailVerificationRoute,
        },
        passwordReset: {
          getEmailContentFn: import { getPasswordResetEmailContent } from "@server/auth/email.js",
          clientRoute: PasswordResetRoute
        },
        allowUnverifiedLogin: false,
      },
  }
}
```

You can only use one of e-mail or username & password authentication in your app. You can't use both at the same time.

### Auth UI components

Wasp now provides a set of UI components for authentication. You can use them to quickly build a login and signup page for your app. The UI changes dynamically based on your Wasp config.

We provide `LoginForm`, `SignupForm`, `ForgotPassworForm`, `ResetPasswordForm` and`VerifyEmailForm` components. You can import them from `@wasp/auth/forms` like:

```js
import { LoginForm } from "@wasp/auth/forms/Login";
import { SignupForm } from "@wasp/auth/forms/Signup";
import { ForgotPasswordForm } from "@wasp/auth/forms/ForgotPassword";
import { ResetPasswordForm } from "@wasp/auth/forms/ResetPassword";
import { VerifyEmailForm } from "@wasp/auth/forms/VerifyEmail";
```

### Database seeding

You can now define JS/TS functions for seeding the database!

```c
app MyApp {
  // ...
  db: {
    seeds: [
      import { devSeedSimple } from "@server/dbSeeds.js",
      import { prodSeed } from "@server/dbSeeds.js",
    ]
  }
}
```

```js
import { createTask } from "./actions.js";

export const devSeedSimple = async (prismaClient) => {
  const { password, ...newUser } = await prismaClient.user.create({
    username: "RiuTheDog",
    password: "bark1234",
  });
  await createTask(
    { description: "Chase the cat" },
    { user: newUser, entities: { Task: prismaClient.task } },
  );
};

//...
```

Run `wasp db seed` to run database seeding. If there is only one seed, it will run that one, or it will interactively ask you to pick one.
You can also do `wasp db seed <name>` to run a seed with specific name: for example, for the case above, you could do `wasp db seed prodSeed`.

### The `api` keyword for defining an arbitrary endpoint and URL

Need a specific endpoint, like `/healthcheck` or `/foo/callback`? Or need complete control of the response? Use an `api` to define one by tying a JS function to any HTTP method and path! For example:

```ts
// main.wasp
api fooBar {
  fn: import { foo } from "@server/apis.js",
  entities: [Task],
  httpRoute: (GET, "/foo/callback")
}

// server/api.ts
import { FooBar } from '@wasp/apis/types'

export const fooBar : FooBar = (req, res, context) => {
  res.set('Access-Control-Allow-Origin', '*') // Example of modifying headers to override Wasp default CORS middleware.
  res.json({ msg: `Hello, ${context.user?.username || "stranger"}!` })
}
```

### E-mail sending support

Wasp now supports sending e-mails! You can use the `emailSender` app property to configure the e-mail provider and optionally the `defaultFrom` address. Then, you can use the `send` function in your backend code to send e-mails.

```ts
// main.wasp
app MyApp {
  emailSender: {
    provider: SendGrid,
    defaultFrom: {
      name: "My App",
      email: "myapp@domain.com"
    },
  },
}

// server/actions.ts
import { emailSender } from '@wasp/email/index.js'

// In some action handler...
const info = await emailSender.send({
    to: 'user@domain.com',
    subject: 'Saying hello',
    text: 'Hello world',
    html: 'Hello <strong>world</strong>'
})
```

### `wasp start db` -> Wasp can now run your dev database for you with a single command

Moving from SQLite to PostgreSQL with Wasp can feel like increase in complexity, because suddenly you have to care about running your PostgreSQL database, providing connection URL for it via env var, and if you checkout somebody's else Wasp project, or your old Wasp project that you have no memory of any more, you also have to figure all that out.

To help with that, we now added `wasp start db`, which runs a development database for you!
That it, all you need to do is run `wasp start db` and you are good to go. No env var setting, no remembering how to run the db.

NOTE: Requires `docker` to be installed and in `PATH`, and docker daemon to be running.

### `wasp test client` -> Wasp can now test your web app code

By leveraging Vitest and some supporting libraries, Wasp now makes it super easy to add unit tests and React component tests to your frontend codebase.

### `pg-boss` upgraded to latest version (8.4.2)

This `pg-boss` release fixes an issue where the node server would exit due to an unhandled exception when the DB connection was lost.

### Bug fixes

- Starts the process of removing the coupling between `usernameAndPassword` and social logins. Now, your `userEntity` no longer requires a `username` or `password` field if you only want to use Google/GitHub for auth.

## v0.9.0

### BREAKING CHANGES

- All client files which use `JSX` need to have either the `.jsx` or the `.tsx` extension. This is because we now use `Vite` under the hood instead of `Create React App`, and `Vite` requires these extensions to be present to process `JSX`` properly.
- The Tailwind and PostCSS config files need to have the `.cjs` extension. These config files are CommonJS modules, and with `Vite` we are using ES modules by default.

### Wasp now uses Vite instead of Create React App

We moved away from using Create React App for the client app. This means that dev startup time will be much faster and we are following the latest best practices for building web apps with React.

### Express `app` and http `server` available in server `setupFn`

Wasp now passes in a context to the server `setupFn` that contains Express `app` and http `server` objects. This can be used as an escape hatch for things like custom routes or WebSocket support.

## v0.8.2

### Non-breaking Changes

- The Dockerfile has been updated to build the server files during the Docker build stage instead of during server startup. This will reduce the memory footprint required for running apps.

### Bug fixes

- Fixes a file lock error that kills CLI when changing entities with `wasp start` running on newer Macs.

### Support for defining the web app's root component

You can now define a root component for your client app. This is useful if you want to wrap your app in a provider or have a common layout. You can define it in `app.client.rootComponent` in your `.wasp` file.

### `wasp deploy` CLI command added

We have made it much easier to deploy your Wasp apps via a new CLI command, `wasp deploy`. 🚀 This release adds support for Fly.io, but we hope to add more hosting providers soon!

### Import Wasp Entity types (on frontend and backend)

You can now import and use the types of Wasp entities anywhere in your code.

Let's assume your Wasp file contains the following entity:

```c
entity Task {=psl
    id          Int     @id @default(autoincrement())
    description String
    isDone      Boolean @default(false)
    user        User    @relation(fields: [userId], references: [id])
    userId      Int
psl=}
```

Here's how you can access and use its type in a backend file:

```typescript
import { Task } from '@wasp/entities/Task'

const getTasks = (args, context) => {
    const tasks: Task[] = // ...
    // ...
}
```

And here's how you can to the same in a frontend file:

```typescript
// ...
import { useQuery } from "@wasp/queries";
import getTasks from "@wasp/queries/getTasks.js";
import { Task } from "@wasp/entities";

type TaskPayload = Pick<Task, "id">;

const Todo = (props: any) => {
  // The variable 'task' will now have the type Task.
  const { data: task } = useQuery<TaskPayload, Task>(getTask, { id: taskId });
  // ...
};
```

### Automatically generated types for Queries and Actions

Wasp now automatically generates appropriate types for the operations specified
in your `.wasp` file. This reduces duplication and eliminates possible errors
(i.e., no way to specify incorrect entities). Assuming your `.wasp` file looks
like this:

```c
query getTasks {
  fn: import { getTasks } from "@server/queries.js",
  entities: [Task]
}
```

You'll get the following feature:

```typescript
import { Task } from "@wasp/entities";
import { GetTasks } from "@wasp/queries";

type Payload = Pick<Task, "isDone">;

// Use the type parameters to specify the Query's argument and return types.
const getTasks: GetTasks<Payload, Task[]> = (args, context) => {
  // Thanks to the definition in your `.wasp` file, the compiler knows the type
  // of `context` (and that it contains the `Task` entity).
  //
  // Thanks to the first type argument in `GetTasks`, the compiler knows `args`
  // is of type `Payload`.
  //
  // Thanks to the second type argument in `GetTasks`, the compiler knows the
  // function must return a value of type `Task[]`.
};
```

### Uninstall command

If you want to uninstall Wasp from your system, you can now do so with:

```bash
wasp uninstall
```

It will remove all of the Wasp binaries and data from your system.

## v0.8.1

### Remove npm version constraint

We are removing the requirement for a specific npm version to enable following the Node.js LTS releases (Node.js LTS releases sometimes bump the major `npm` version).
We are still requiring Node.js to be version 18, but the `npm` version can be anything and for most of Wasp users it will be the version that comes with Node.js.

## v0.8.0

### BREAKING CHANGES

- Social auth had several breaking changes as we added a new provider (GitHub).
  - Buttons and sign in URLs now have a different, standardized import name for each provider.
    - Google exe: `import { SignInButton as GoogleSignInButton, signInUrl, logoUrl } from '@wasp/auth/buttons/Google'`
  - Buttons themselves have been restyled to make them more uniform, and no longer take an optional `height` parameter.
  - Social config object now use a `clientID` property instead of `clientId`.

### GitHub added as a social login

We have added GitHub as another social login option. It is as easy to use as Google, and only requires adding `gitHub` to your `app.auth.methods` plus two environment variables (`GITHUB_CLIENT_ID` and `GITHUB_CLIENT_SECRET`)! Check out the docs for more.

## v0.7.3

### MINOR CLI BREAKING CHANGE

- The CLI command for applying a migration with a name has changed from `wasp db migrate-dev foo` to `wasp db migrate-dev --name foo`. This allowed us to add more flags, like `--create-only`.

### Bug fixes

- Again fixed Dockerfile generated with `wasp build` (after fixing it only half-way last time :facepalm) -> Prisma would break due to unsupported version of openssl.

## v0.7.2

### Bug fixes

- Fixed Dockerfile generated with `wasp build` -> Prisma would break due to unsupported version of openssl.
  https://github.com/wasp-lang/wasp/issues/877

## v0.7.1

### Bug fixes

- Fixed a bug that was causing Wasp to forget about compiling backend code before running it in production

## v0.7.0 - Beta Release!

### BREAKING CHANGES

- Updates Create React App from version 4.0.3 to 5.0.1. This brings many improvements as well as downstream library updates. It also has a list of possible breaking changes: https://github.com/facebook/create-react-app/blob/main/CHANGELOG.md
- Updates Prisma from version 3.15.2 to 4.5.0. Please check out their upgrade guide: https://www.prisma.io/docs/guides/upgrade-guides/upgrading-versions/upgrading-to-prisma-4 and release notes: https://github.com/prisma/prisma/releases for any possible breaking changes.
- Removes default `index.css` file that provided basic `body` defaults. Now, there is no default CSS applied.
- Updates required Node LTS version from version 16 to version 18. This Node ecosystem change happened on 2022-10-25: https://github.com/nodejs/Release

#### Significant changes to Wasp project structure

This was the file tree of a newly generated project in the previous version of Wasp
(i.e., this was what you used to get by running `wasp new project`):

```
.
├── ext
│   ├── Main.css
│   ├── MainPage.js
│   ├── .waspignore
│   └── waspLogo.png
├── .gitignore
├── main.wasp
└── .wasproot
```

This is the file tree of a newly generated project in the newest release of Wasp (i.e., this is what you will
get by running `wasp new project` from this point onwards):

```
.
├── .gitignore
├── main.wasp
├── src
│   ├── client
│   │   ├── Main.css
│   │   ├── MainPage.jsx
│   │   ├── react-app-env.d.ts
│   │   ├── tsconfig.json
│   │   └── waspLogo.png
│   ├── server
│   │   └── tsconfig.json
│   ├── shared
│   │   └── tsconfig.json
│   └── .waspignore
└── .wasproot
```

Main differences:

- All server-side code must be located inside the `src/server` directory. Wasp
  declarations must import this code with `import foo from "@server/foo.js"`
  (instead of `import foo from "@ext/foo.js"`)
- All client-side code must be located inside the `src/client` directory. Wasp
  declarations must import this code with `import foo from "@client/bar.js"`
  (instead of `import bar from "@ext/bar.js"`)
- All shared code (i.e., used on both the client and the server) must be
  located inside the `src/shared` and imported where needed through a relative import.
- Each of these subdirectories (i.e., `src/server`, `src/client`, and
  `src/shared`) comes with a pregenerated `tsconfig.json` file. This file helps
  with IDE support (e.g., jumping to definitions, previewing types, etc.) and you
  shouldn't delete it. The same goes for `react-app-env.d.ts`

The new structure is fully reflected in [our docs](https://wasp.sh/docs/language/overview), but we'll also
provide a quick guide for migrating existing projects.

##### Migrating an existing Wasp project to the new structure

You can easily migrate your old Wasp project to the new structure by following a
series of steps. Assuming you have a project called `foo` inside the
directory `foo`, you should:

1. Install the latest version of Wasp
2. Rename your project's root directory to something like `foo_old`
3. Create a new project by running `wasp new foo`
4. Copy all server-side code from `foo_old/ext` to `foo/src/server`
5. Copy all client-side code from `foo_old/ext` to `foo/src/client`
6. Copy all shared code (if any) from `foo_old/ext` to `foo/src/shared` and
   adapt imports in files that reference it:
   - For example, `import bar from './bar.js'` becomes `import bar from "../shared/bar.js"`
7. Copy all lines you might have added to `foo_old/.gitignore` into
   `foo/.gitignore`
8. Finally, copy `foo_old/main.wasp` to `foo/main.wasp` and correct external
   imports: - Queries, Actions, Jobs, and the Server setup function must import their code from `@server` - Pages and the Client setup function must import their code from `@client`

   For example, if you previously had something like:

   ```js
   page LoginPage {
     // This previously resolved to ext/LoginPage.js
     component: import Login from "@ext/LoginPage.js"
   }

   // ...

   query getTasks {
     // This previously resolved to ext/queries.js
     fn: import { getTasks } from "@ext/queries.js",
   }
   ```

   You should change it to:

   ```js
   page LoginPage {
     // This resolves to src/client/LoginPage.js
     component: import Login from "@client/LoginPage"
   }

   // ...

   query getTasks {
     // This resolves to src/server/queries.js
     fn: import { getTasks } from "@server/queries.js",
   }
   ```

   Do this for all external imports in your `.wasp` file. After you're done, there shouldn't be any occurences of the string `"@ext"`.

That's it! You should now have a fully working Wasp project in the `foo` directory.

### [NEW FEATURE] TypeScript support

Wasp now allows you to write TS and TSX files. Some (but not all) Wasp features
come with type definitions. Except more type definitions and even better
integration with TypeScript in future versions!

### [NEW FEATURE] Dockerfile customization

You can now customize the default Wasp Dockerfile by either extending/replacing our build stages or using your own custom logic. To make use of this feature, simply add a Dockerfile to the root of your project and it will be appended to the bottom of the existing Wasp Dockerfile.

### [NEW FEATURE] Tailwind CSS support

You can now use the Tailwind CSS framework in your project by simply adding two config files. Check out the Integrations section of our Docs for more!

## v0.6.0.0 (2022/09/29)

### BREAKING CHANGES

- The `EmailAndPassword` auth method has been renamed `usernameAndPassword` to better reflect the current usage. Email validation will be addressed in the future.

  - This means the `auth.userEntity` model should now have field called `username` (instead of `email`, as before).

    - If you'd like to treat the old `email` field as `username`, you can create a migration file like so:

      ```bash
      $ cd migrations
      $ mkdir "migrations/$(date -n +%Y%m%d%H%M%S)_some_name" && touch $_/migration.sql
      ```

      You can then add contents like the following:

      ```sql
        -- Drop the old index (NOTE: name may vary based on Prisma version)
      DROP INDEX "User_email_key";

      -- Alter the table to rename the column, thus preserving the data
      ALTER TABLE "User"
      RENAME COLUMN "email" TO "username";

      -- Create a new index
      CREATE UNIQUE INDEX "User_username_key" ON "User"("username");
      ```

      - NOTE: If you simply changed `email` to `username` in your .wasp file, Prisma will try to drop the table and recreate it, which is likely not what you want if you have data you want to preserve.

    - If you would like to add a new `username` column and keep `email` as is, be sure to add a calculated value in the migration (perhaps a random string, or something based on the `email`). The `username` column should remain `NOT NULL` and `UNIQUE`.

- `WASP_WEB_CLIENT_URL` is now a required environment variable to improve CORS security. It is set by default in development. In production, this should point to the URL where your frontend app is being hosted.
- The generated Dockerfile has been updated from `node:14-alpine` to `node:16-alpine`.
- Wasp Jobs callback function arguments have been updated to the following: `async function jobHandler(args, context)`. Jobs can now make use of entities, accessed via `context`, like Operations. Additionally, the data passed into the Job handler function are no longer wrapped in a `data` property, and are now instead accessed exactly as they are supplied via `args`.
- React got updated to React 17.

### [NEW FEATURE] Google is now a supported authentication method!

You can now offer your users the ability to sign in with Google! Enabling it is just a few lines and offers a fast, easy, and secure way to get users into your app! We also have a comprehensive setup guide for creating a new app in the Google Developer Console.

Stay tuned, as more external auth methods will be added in the future. Let us know what you'd like to see support for next!

### [NEW FEATURE] Wasp Language Server

Now, your installation of Wasp also brings Wasp language server with it! This means live error reporting in Wasp files in supported IDEs (currently only VSCode).

Make sure to update your Wasp VSCode extension to get the benefits of Wasp Language Server.

### [NEW FEATURE] Optimistic updates via useAction hook

We added `useAction` hook to our JS API, which allows you to specify optimistic update details for an Action.
This means that, if you have a good idea of how an Action will affect the state on the client, you can perform those changes immediately upon its call (instead of waiting for Action to finish), by modifying what specific Queries currently return.
Once Action is actually done, related Queries will be unvalidated as usual and therefore fetch the real result, but in the meantime the changes you specified via optimistic updates will be visible.

This is great for apps where there is a lot of interactivity and you want the UI to update instantly with your changes, even as they are still being saved to the server.

Check out https://wasp.sh/docs/language/features#the-useaction-hook for more details.

### Bug fixes

- Works around a `sodium-native` bug (used by a Wasp dependency, `secure-password`) that caused signup/login runtime issues with Heroku deployments by downgrading it from v3.4.1 to v3.3.0 via a `package.json` override. Ref: https://github.com/sodium-friends/sodium-native/issues/160
- Improved warnings by Wasp to do database migration -> now there are less false positives.

---

## v0.5.2.1 (2022/07/14)

### Bug fixes

- Made wasp CLI more robust regarding encoding used on the machine.
- Worked around the bug in latest npm, so that Wasp now again supports latest LTS npm version.

---

## v0.5.2.0 (2022/06/23)

### Upgraded Prisma to latest version (13.15.2)

Among various other things, this brings support for OpenSSL3. So if you couldn't run Wasp on your operating system due to Prisma not supporting OpenSSL3, those days are over!

---

## v0.5.1.0 (2022/06/17)

### [NEW FEATURES]

- There is now `app.client.setup` function in .wasp that you can use to define custom setup you want to do on client before on its initialization.
- You can now configure the React Query's QueryClient by calling special function exposed by Wasp in your JS (in `app.client.setup`).

### Various improvements and bug fixes

- Limited Wasp node version to <=16.15.0 for now, since there is a problem with later versions and how Wasp uses `npx`.
- Reduced some of the redundant warning messages in Wasp CLI.
- Fixed unresponsive UI on server reload.

---

## v0.5.0.0 (2022/05/18)

### [NEW FEATURE] Wasp now has support for running Jobs!

If you have server tasks that you do not want to handle as part of the normal request-response cycle, now Wasp allows you to make that function a Job and it will gain some "superpowers"!

Jobs will persist between server restarts, can be retried if they fail, and they can even be delayed until the future (or have a recurring schedule)!

Some examples where you may want to use a Job on the server include sending an email, making an HTTP request to some external API, or doing some nightly calculations.

To run Jobs, you don't need any additional infrastructure at the moment, just a Postgre database that you anyway need to deploy Wasp to production.

### BREAKING CHANGES

- Wasp now requires latest LTS version of NodeJS
  - We had a bit of issues with being too relaxed on the version of NodeJS that can be used with Wasp so we tightened it up a bit.
    We also added a more thorough check in Wasp for it, that will warn you very explicitly if you are using the wrong version of Node.
- Updated react-query to v3
  - This brings some new features from react query while also laying the foundation for the further features we are building on top of it in Wasp (coming soon!).
- Updated python to python3 in Dockerfile generated upon `wasp build`.

### Various improvements

- Finally fixed a bug with orphaned processes in development.
- Various other bug fixes, doc improvements, and refactorings.

---

## v0.4.0.0 (2022/02/23)

### [BREAKING CHANGE] Upgrading Prisma to version 3.9.1

We are happy to announce Wasp is now using a much newer version of Prisma! This change does not impact the Wasp DSL support for Prisma, but it does come with some caveats from Prisma based on your usage. Please see this note for any breaking changes: https://www.prisma.io/docs/guides/upgrade-guides/upgrading-versions/upgrading-to-prisma-3

_Note: When you first migrate after upgrading, you will likely see a new migration created for 3.x specific features related to updating foreign keys and indexes._

### Various improvements

- Automatically regenerating your Prisma client, as needed, based on your Prisma schema changes.
- Tracking your NPM project dependency changes and automatically invoking `npm install`, as needed, so you are always up to date.
- and more!

---

## v0.3.0.0 (2022/02/04)

### [BREAKING CHANGE] New Wasp-lang syntax!

Mostly it is very similar to what it was before, with some following bigger changes:

- `auth`, `dependencies`, and couple of other "singleton" delcarations now became part of `app` declaration.
- All declarations now need to have name, including `route`.
- `route` has different syntax.
- `dependencies` have different syntax.

For exact details about new syntax, check https://wasp.sh/docs/language/syntax .

### Various improvements

- Better compiler error messages.
- Nicer CLI output.
- Added delay on recompilation to avoid redundant recompiling.
- Added `onAuthSucceededRedirectTo` field in `app`.
- and more!
