---
title: "Deployment extras: custom domain, CDN and DDoS"
sidebar_label: Extras
description: Set up a custom domain for a Wasp app, add a CDN and DDoS protection such as Cloudflare, and read how production ready Wasp apps are.
---

# Deployment extras

In this section, we will cover some additional topics that are important for deploying Wasp apps in production.

### Custom domain setup

A custom domain is the address that your users visit from their browsers, like `https://myapp.com`. Your whole app uses it, both the client and the server, so you only need one.

#### How to do it?

It's usually a two-step process:

1. Set up the **DNS records** for the domain.

   This will depend on your hosting provider. You can usually do this by adding an `A` record in your DNS settings that points to the app's IPv4 address. You often set the `AAAA` record for IPv6 address as well. Some hosting providers ask you to set the `CNAME` record instead of the `A` and `AAAA` records.

:::note Using `wasp deploy`?

Check out how to set up custom domains with [Fly.io](./methods/wasp-deploy/fly.md#custom-domain) or [Railway](./methods/wasp-deploy/railway.md#custom-domain).

:::

2. Set up the **environment variables** for the app.

   Wasp needs to know your app's address, for example for the links in the emails it sends and for logging in with Google. Set both of [these variables](./env-vars.md#app-address) to your domain:

   ```bash
   WASP_WEB_CLIENT_URL=https://myapp.com
   WASP_SERVER_URL=https://myapp.com
   ```

If you use [social auth](../features/auth/social-auth/overview.md), also add the callback URL with your new domain in the provider's settings, like `https://myapp.com/api/auth/google/callback`.

#### Using more than one domain

Your app can answer on more than one domain, like `www.myapp.com` and `myapp.com`. Set the environment variables to the main one. If a user starts to log in with a provider like Google on another domain, Wasp first sends them to the main one, and they stay there.

A user who logs in on one domain isn't logged in on the others, so we recommend that you redirect the other domains to the main one. You can do that with your DNS provider or reverse proxy.

### DDoS protection and CDN recommendations

When deploying your Wasp app, you might want to consider using a Content Delivery Network (CDN) and DDoS protection service to improve the performance and security of your app:

1. **Content Delivery Network (CDN)** is a network of servers distributed worldwide that caches static assets like images, CSS, and JavaScript files.

   Using a CDN in front of your **app** can help with caching static assets and serving them faster to users around the world. When a user requests a file, the CDN serves it from the server closest to the user, improving load times.

2. **Distributed Denial of Service (DDoS)** attacks are a common threat to web applications.

   Attackers send a large amount of traffic to your server, overwhelming it and making it unavailable to legitimate users. You can use a DDoS protection service to protect your app from these attacks.

We recommend using [Cloudflare](https://www.cloudflare.com/) for both CDN and DDoS protection. It's easy to set up and provides a free tier that should be enough for most small to medium-sized apps.

A CDN should only cache the client's files, not the answers of your server. The names of the files under `/_wasp/` change when their content does, so it's safe to cache those for a long time. If your app uses [WebSockets](../features/websockets.md), check that the CDN forwards their connections.

There are other CDN providers like [Fastly](https://www.fastly.com/), [Bunny](https://bunnycdn.com/) and [Amazon Cloudfront](https://aws.amazon.com/cloudfront/) that you can consider as well.

### Are Wasp apps production ready?

As we mentioned in the [overview](./overview.md), what we call **Wasp apps** are made of three pieces: the client, the server, and the database.

For the server, we are using Node.js and the battle-tested Express.js framework. For the database, we are using PostgreSQL, which is a powerful and reliable database system. For the client, we are using React and Vite, which are both widely used and well-maintained.

Each of these pieces is production-ready on its own, and Wasp just makes it easy to connect them together. Keep in mind that Wasp is still considered beta software, so there might be some rough edges here and there.
