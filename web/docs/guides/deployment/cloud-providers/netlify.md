---
title: "Netlify: why a Wasp app can't run there yet"
sidebar_label: Netlify
description: "Netlify can't run a Wasp app yet: Netlify Functions don't give Wasp's server the Node.js requests it needs. Deploy to a provider that runs a Node.js server or a Docker image instead."
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Netlify

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.27", Netlify: new Date("2026-12-22") }} />

## Wasp on Netlify

Your Wasp app's client and server run together, as one app on one address. You can't host only the client on Netlify, as you could before Wasp 0.27. If that's how you host your app, read [Host the client and the server on one address](../../../migration-guide.md#separate-hosting).

Netlify can't run a whole Wasp app yet:

- Netlify runs your app's server code in [Netlify Functions](https://docs.netlify.com/build/functions/overview/), which receive standard web requests. Wasp's server is built on Express, which needs Node.js requests. On Netlify, your pages would load, but auth, Operations and APIs wouldn't work.
- Netlify Functions stop between requests, so [Jobs](../../../features/jobs.md) and [WebSockets](../../../features/websockets.md) wouldn't work either.

Deploy your app to a provider that runs a Node.js server or a Docker image instead. You can follow one of the [other guides](../../../deployment/methods/cloud-providers.md#guides), like [Fly.io](./flyio.md), [Railway](./railway.md) or [Render](./render.md). If you want a serverless provider, read the [Vercel guide](./vercel.md).
