---
title: Prerendering Wasp routes for SEO and AI crawlers
sidebar_label: Prerendering
description: Prerender Wasp routes to static HTML at build time, so search engines and AI crawlers can read them without JavaScript. Auth-required pages cannot use it.
---

import { CardLink } from '@site/src/components/CardLink'

# Prerendering

By default, Wasp apps are single-page applications: the browser downloads JavaScript, and React renders the page on the client. This means search engines, AI crawlers, and users on slow connections see a blank page until JavaScript loads and executes.

Wasp can **prerender** specific routes at build time, producing static HTML files that are served immediately. The page then hydrates on the client for full interactivity.

This gives you:

- **Better SEO:** search engines index real HTML content instead of an empty shell.
- **LLM and AI readability:** AI crawlers (ChatGPT, Perplexity, Claude, etc.) can read your content directly.
- **Faster performance on user experience:** users see content immediately (better [Largest Contentful Paint](https://developer.chrome.com/docs/lighthouse/performance/lighthouse-largest-contentful-paint)), with no layout shift from content loading in (better [Cumulative Layout Shift](https://web.dev/articles/cls)).
- **Works without JavaScript:** content is visible even before the browser loads your JS bundle.

## Enabling prerendering

You can add the `prerender` option to a Route spec to enable prerendering. The only [limitation](#limitations) is that the route must **not** have the `authRequired` property turned on.

Once `prerender` is enabled, Wasp will know to render this route's HTML when you build your app. The generated HTML is served directly to browsers and crawlers, then we [hydrate](https://react.dev/reference/react-dom/client/hydrateRoot) the page for full interactivity.

### Static routes

For routes with no [dynamic segments](../features/pages-and-routes.md#dynamic-segments), you can just set `prerender: true`:

```ts title="main.wasp.ts"
import { app, page, route } from "@wasp/spec";
import { AboutPage } from "./src/AboutPage" with { type: "ref" };
import { LandingPage } from "./src/LandingPage" with { type: "ref" };

export default app({
  // ...
  spec: [
    route("LandingRoute", "/", page(LandingPage), {
      // highlight-next-line
      prerender: true,
    }),
    route("AboutRoute", "/about", page(AboutPage), {
      // highlight-next-line
      prerender: true,
    }),
  ],
});
```

### Dynamic routes

If your route has [dynamic segments](../features/pages-and-routes.md#dynamic-segments), you'll need to declare with which data you want to prerender them, by passing an array of concrete paths:

```ts title="main.wasp.ts"
import { app, page, route } from "@wasp/spec";
import { CountryPage } from "./src/CountryPage" with { type: "ref" };

export default app({
  // ...
  spec: [
    route("CountryRoute", "/supported-countries/:country", page(CountryPage), {
      // highlight-next-line
      prerender: ["/supported-countries/us", "/supported-countries/es"],
    }),
  ],
});
```

The prerendered paths must match the route's pattern, with all dynamic segments replaced by concrete values. All paths not declared in the `prerender` array will still work, but they will be rendered on the client as normal, instead of being prerendered.

### Generating prerendered paths from data

If you have a lot of dynamic paths to prerender, you can generate the list of paths from your data or other sources. For example, if you want to prerender the routes for your Top 10 countries, you can fetch them from your analytics and generate the paths:

```ts title="main.wasp.ts"
import { app, page, route } from "@wasp/spec";
import { CountryPage } from "./src/CountryPage" with { type: "ref" };

async function getTopCountries(): Promise<string[]> {
  const response = await fetch("https://api.my-analytics.com/top-countries");
  return await response.json();
}

export default app({
  // ...
  spec: [
    route("CountryRoute", "/supported-countries/:country", page(CountryPage), {
      // highlight-start
      prerender: (await getTopCountries()).map(
        (country) => `/supported-countries/${country}`,
      ),
      // highlight-end
    }),
  ],
});
```

[Wasp Spec files](../features/spec.md) run like regular Node.js scripts, so you can use any Node.js APIs (like `fs`, `path`, or `fetch`), or npm libraries, to generate the prerendered paths.

## How it works

By default, building your app generates a single HTML page that serves as the entry point for all routes. When a request comes in, the server sends this HTML, and React renders the appropriate page on the client. This is called a Single-Page Application (SPA) architecture.

But for prerendered routes, Wasp will call them at build time, and render your page components as HTML, with special markers to allow for hydration. This HTML is then written to a file placed in the build output alongside the rest of the client's files. Your server sends the files before it runs any other code, so a prerendered page wins over a `GET` API at the same path.

When a request hits a prerendered route's path, the server sends the pre-built HTML directly. Once the browser loads the JavaScript bundle, React hydrates the static HTML into a fully interactive app, no second render needed.

Routes that haven't enabled prerendering continue to work as before: the server sends the SPA page, and the client renders the page from scratch.

## When to use prerendering

Prerendering works best for pages where the content is known at build time:

- Landing pages and marketing pages
- About, pricing, and FAQ pages
- Blog posts or documentation
- Any page with mostly static content that doesn't depend on the logged-in user

:::tip
Prerendering is especially valuable if you want your content to be indexed by search engines or readable by AI assistants like ChatGPT, Perplexity, or Claude.
:::

You can learn more in our SEO guide, which explains exactly how prerendering helps search engines index your content:

<CardLink
  to="/docs/guides/optimization/seo"
  kind="guide"
  title="SEO guide"
  description="Learn how to make your Wasp app more discoverable by search engines."
/>

## Limitations {#limitations}

### No auth-required pages

Routes pointing to pages with `authRequired: true` cannot be prerendered, since the page content depends on the logged-in user.

```ts title="main.wasp.ts"
import { app, page, route } from "@wasp/spec";
import { DashPage } from "./src/DashPage" with { type: "ref" };

export default app({
  // ...
  spec: [
    // ❌ Won't compile (authRequired is true)
    route("DashRoute", "/dashboard", page(DashPage, { authRequired: true }), {
      prerender: true,
    }),
  ],
});
```

Wasp reports an error at compile time if you try to prerender an auth-required page.

## Troubleshooting

### The server's URL is missing its domain

Wasp doesn't know your app's domain while it prerenders, so [`config.apiUrl`](./accessing-app-config.md#client-configuration-object) only contains a path at that point. In the browser it's a full URL, so don't put it in the HTML of a prerendered page, for example in a link, because the two [wouldn't match](#hydration-mismatches). Use the path on its own instead, like `/api/export`. If you need a full URL in the prerendered HTML, for example in a social sharing tag, write your domain in the code or pass it in a [client env var](./env-vars.md#client-env-vars).

### Hydration mismatches

When React hydrates a prerendered page, it expects the prerendered HTML to match what the client renders. If they differ, React logs a warning and may discard the prerendered HTML, losing the performance benefits.

#### Common causes

- **Checking for `window` or `document`:** code like `typeof window !== 'undefined'` or `import.meta.env.SSR` returns different values on the prerender vs. the client, and might change everything that depends on it.
- **Non-deterministic values during render:** functions like `Date.now()` or `Math.random()` produce different results on each render.
- **Browser-only APIs:** accessing `window.innerWidth`, `navigator.userAgent`, `localStorage`, or similar APIs during render will fail while prerendering. This also applies to some third-party libraries that access these APIs, or less obvious JS APIs like `Intl.DateTimeFormat`, which can use different timezones and locales on the prerender vs. client.

#### How to fix: the `useIsClient` pattern

The fix is to render the same content on both the prerender and the client during the initial render, then add client-only behavior after hydration using `useEffect`.

Here's an example of the **wrong** approach:

```tsx title="src/LandingPage.tsx" auto-js
// ❌ Causes a hydration mismatch
export function LandingPage() {
  const isClient = typeof window !== "undefined";
  return <p>{isClient ? "Client content" : "Prerendered content"}</p>;
}
```

And the **correct** approach:

```tsx title="src/LandingPage.tsx" auto-js
// ✅ No hydration mismatch
import { useState, useEffect } from "react";

function useIsClient() {
  const [isClient, setIsClient] = useState(false);
  useEffect(() => {
    setIsClient(true);
  }, []);
  return isClient;
}

export function LandingPage() {
  const isClient = useIsClient();
  return <p>{isClient ? "Client content" : "Prerendered content"}</p>;
}
```

#### Further reading

React has some documentation on [hydration](https://react.dev/reference/react-dom/client/hydrateRoot), which is relevant to Wasp prerendering. In particular, you may find useful the section on [suppressing unavoidable errors](https://react.dev/reference/react-dom/client/hydrateRoot#suppressing-unavoidable-hydration-mismatch-errors), or the one on [handling legitimate differences between client and server content](https://react.dev/reference/react-dom/client/hydrateRoot#handling-different-client-and-server-content).

## API reference

<CardLink
  to="../api/@wasp/spec#prerender"
  kind="api"
  title="Route.prerender"
  description="The full description of the prerender option of the route spec."
/>
