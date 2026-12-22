---
title: "Cloudflare: why a Wasp app can't run on Workers yet"
sidebar_label: Cloudflare
description: "Cloudflare Workers can't run a Wasp app yet: they don't run the Node.js packages Wasp's server needs. Deploy to another provider and use Cloudflare as a CDN in front of it."
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Cloudflare

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.27", "Cloudflare Workers": new Date("2026-12-22") }} />

## Wasp on Cloudflare Workers

Your Wasp app's client and server run together, as one app on one address. You can't host only the client on Cloudflare Workers, as you could before Wasp 0.27. If that's how you host your app, read [Host the client and the server on one address](../../../migration-guide.md#separate-hosting).

Cloudflare Workers can't run a whole Wasp app yet. Workers aren't Node.js, and Wasp's server needs it:

- Wasp hashes passwords and talks to your database with packages that use native Node.js code, which Workers can't run. Building your app for Workers fails.
- Wasp's server is built on Express, which needs Node.js requests.
- Workers stop between requests, so [Jobs](../../../features/jobs.md) and [WebSockets](../../../features/websockets.md) wouldn't work.

Deploy your app to a provider that runs a Node.js server or a Docker image instead. You can follow one of the [other guides](../../../deployment/methods/cloud-providers.md#guides), like [Fly.io](./flyio.md), [Railway](./railway.md) or [Render](./render.md).

You can still use Cloudflare in front of your app, as a CDN and for DDoS protection. Read [DDoS protection and CDN recommendations](../../../deployment/extras.md#ddos-protection-and-cdn-recommendations).
