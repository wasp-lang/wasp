/**
 * Runtime configuration and environment variables of your app's client.
 *
 * @module
 */

/**
 * The client's configuration object.
 *
 * @example
 * ```ts
 * import { config } from "wasp/client";
 *
 * console.log(config.apiUrl);
 * ```
 *
 * @see [Accessing the configuration](https://wasp.sh/docs/advanced/accessing-app-config)
 */
export declare const config: ClientConfig;

/** The type of the {@link config} object. */
export type ClientConfig = {
  /**
   * The path of your server, without a trailing slash. Use it to call your
   * server, e.g. `${config.apiUrl}/my-api`.
   *
   * It's your `client.baseDir` (e.g. `/my-app`), or an empty string if you
   * don't set one, because the client and the server share the same address.
   * For a full URL, use {@link useApiUrl}.
   */
  apiUrl: string;
};

/**
 * Returns the full URL of your server, without a trailing slash (e.g.
 * `https://example.com/my-app`). Use it to show the URL to your users, or to
 * give it to other apps.
 *
 * In the browser, it's the origin of the current page plus your
 * `client.baseDir`. Wasp only knows it in the browser, so while it
 * [prerenders](https://wasp.sh/docs/advanced/prerendering) your pages, and
 * until the page hydrates, it's the `WASP_WEB_CLIENT_URL` env var you set when
 * building your app, or {@link ClientConfig.apiUrl | config.apiUrl} if you
 * didn't. It updates after hydration, without a hydration error.
 *
 * @example
 * ```tsx
 * import { useApiUrl } from "wasp/client";
 *
 * export function ApiDocs() {
 *   const apiUrl = useApiUrl();
 *   return <code>curl {apiUrl}/api/tasks</code>;
 * }
 * ```
 *
 * @see [Accessing the configuration](https://wasp.sh/docs/advanced/accessing-app-config)
 */
export declare function useApiUrl(): string;

export type { ClientErrorContext, ClientOnErrorFn } from "@wasp/lib-client";

/**
 * The client's validated environment variables.
 *
 * It contains the env vars you validate with the `client.envValidationSchema`
 * field of the app spec. It leaves out any other env var, even if its name
 * starts with `REACT_APP_`.
 *
 * Wasp validates `import.meta.env` with your validation schema, both when Vite
 * starts (in development and when building) and when the client code loads.
 *
 * Client env vars are embedded into the client code at build time, so anyone
 * can read them. Never store secrets in them. Their names must start with
 * `REACT_APP_`.
 *
 * You can also read `import.meta.env.REACT_APP_SOME_VAR_NAME` directly, but we
 * don't recommend it: `import.meta.env` isn't validated, and missing env vars
 * can cause runtime errors.
 *
 * @example
 * ```ts
 * import { env } from "wasp/client";
 *
 * const analyticsId = env.REACT_APP_ANALYTICS_ID;
 * ```
 *
 * @see [Client env vars](https://wasp.sh/docs/advanced/env-vars#client-env-vars)
 * @see [Custom env var validations](https://wasp.sh/docs/advanced/env-vars#custom-env-var-validations)
 * @see {@link "env"!defineEnvValidationSchema | defineEnvValidationSchema} to define your validation schema.
 */
export declare const env: ClientEnv;

/** The type of {@link env}. */
type ClientEnv = {
  /**
   * The env vars from your `client.envValidationSchema`, with the types your
   * Zod schema outputs.
   */
  [name: string]: unknown;
};

/**
 * The HTTP methods that a {@link Route} can use. These are the methods of
 * Wasp's Operations and APIs, except for the `ALL` method that you can declare
 * an API with.
 *
 * Use it to describe a {@link Route}, for example when mocking an API with the
 * `mockApi` helper that {@link "client/test"!mockServer | mockServer} returns.
 */
export { HttpMethod } from "@wasp/lib-sdk-core";

/**
 * An HTTP method and path that identify an endpoint of your server.
 *
 * @example
 * ```ts
 * import { HttpMethod, type Route } from "wasp/client";
 *
 * const route: Route = { method: HttpMethod.Get, path: "/foo/bar" };
 * ```
 */
export type { Route } from "@wasp/lib-sdk-core";
