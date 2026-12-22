import * as streamConsumers from "node:stream/consumers";
import assert from "node:assert/strict";
import type { ReactNode } from "react";
import { prerenderToNodeStream as reactPrerender } from "react-dom/static";
import {
  createStaticHandler,
  createStaticRouter,
  StaticRouterProvider,
} from "react-router";

import { Layout } from "wasp/client/app/layout";
import { WaspApp } from "wasp/client/app";
// Nitro replaces these imports with the URLs of the files the module needs.
import builtClientAssets from "/@wasp/client-entry.tsx?assets=client";

import { routeObjects } from "/@wasp/routes.tsx"

const PRERENDERED_PATHS: string[] = ["/", "/prerender", "/prerender-instances/martin", "/prerender-instances/matija", "/hydration-mismatch"];

/**
 * Nitro calls this for the paths of the app's pages, in development and while
 * prerendering.
 */
export default {
  async fetch(request: Request): Promise<Response> {
    const path = getPathInApp(new URL(request.url).pathname);
    const isFallbackPage = !PRERENDERED_PATHS.includes(path);

    try {
      const html = await renderPage({
        isFallbackPage,
        content: isFallbackPage ? undefined : await renderRoute(request),
      });
      return makePageResponse(html);
    } catch (error) {
      if (!import.meta.env.DEV) {
        throw error;
      }
      console.error(error);
      return makePageResponse(renderDevErrorPage(error), 500);
    }
  },
};

function makePageResponse(html: string, status = 200): Response {
  return new Response(html, {
    status,
    headers: {
      "Content-Type": "text/html; charset=utf-8",
      // Tells Wasp's Vite plugin to run `transformIndexHtml` on this page.
      ...(import.meta.env.DEV && { "X-Wasp-Dev-Page": "true" }),
    },
  });
}

/**
 * Shows the error like Vite does, so the page reloads when the user fixes it.
 */
function renderDevErrorPage(error: unknown): string {
  const { message, stack } =
    error instanceof Error ? error : new Error(String(error));
  const serializedError = JSON.stringify({ message, stack: stack ?? "" })
    // So the error can't close the script.
    .replaceAll("<", "\\u003c");
  return `<!DOCTYPE html>
<html lang="en">
  <head><title>Error</title></head>
  <body>
    <script type="module">
      import { ErrorOverlay } from "${import.meta.env.BASE_URL}@vite/client";
      document.body.append(new ErrorOverlay(${serializedError}));
    </script>
  </body>
</html>`;
}

const { query, dataRoutes } = createStaticHandler(routeObjects, {
  basename: "/",
});

async function renderPage({
  isFallbackPage,
  content,
}: {
  isFallbackPage: boolean;
  content: ReactNode;
}): Promise<string> {
  const clientAssets = import.meta.env.DEV
    ? await renderDevClientAssets()
    : renderBuiltClientAssets();

  const fullAppTree = (
    <Layout isFallbackPage={isFallbackPage} clientAssets={clientAssets}>
      <WaspApp>
        {content}
      </WaspApp>
    </Layout>
  );

  const WASP_SSR_DATA: WaspSSRData = { isFallbackPage };

  const { prelude } = await reactPrerender(fullAppTree, {
    bootstrapScriptContent: `window.__WASP_SSR_DATA__=${JSON.stringify(WASP_SSR_DATA)};`,
  });
  return streamConsumers.text(prelude);
}

async function renderRoute(request: Request): Promise<ReactNode> {
  const context = await query(new Request(request.url));
  assert(
    !(context instanceof Response),
    "Redirects from React Router's `loader`s are not supported",
  );
  if (context.errors && !import.meta.env.DEV) {
    // Otherwise the prerendered page would be React Router's error page.
    throw Object.values(context.errors)[0];
  }

  const router = createStaticRouter(dataRoutes, context);

  return <StaticRouterProvider router={router} context={context} />;
}

function renderBuiltClientAssets(): ReactNode {
  const { entry, js, css } = builtClientAssets;
  return (
    <>
      <script type="module" crossOrigin="" src={entry} />
      {js
        .filter(({ href }) => href !== entry)
        .map(({ href }) => (
          <link key={href} rel="modulepreload" crossOrigin="" href={href} />
        ))}
      {css.map(({ href }) => (
        <link key={href} rel="stylesheet" crossOrigin="" href={href} />
      ))}
    </>
  );
}

/**
 * In development, Vite adds the styles to the page with JavaScript, so without
 * the links the page would flash without styles until it runs.
 */
async function renderDevClientAssets(): Promise<ReactNode> {
  const { default: devAssets } = await import("/@wasp/routes.tsx?assets=ssr");
  return (
    <>
      <script type="module" src="/@wasp/client-entry.tsx" />
      {devAssets.css.map(({ href, ...props }) => (
        <link key={href} rel="stylesheet" href={removeBasePath(href)} {...props} />
      ))}
    </>
  );
}

function getPathInApp(pathname: string): string {
  const path = removeBasePath(pathname);
  return path === "/" ? path : path.replace(/\/$/, "");
}

/** In development, Vite adds the base path to all the URLs in the page. */
function removeBasePath(path: string): string {
  const basePath = import.meta.env.BASE_URL.replace(/\/$/, "");
  return path.startsWith(`${basePath}/`) ? path.slice(basePath.length) : "/";
}
