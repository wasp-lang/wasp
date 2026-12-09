<div>
  <!-- INTRO -->
  <div align=center>
    <img height="80px" src="https://user-images.githubusercontent.com/1536647/77317442-78625700-6d0b-11ea-9822-0fb21e557e87.png"/>
    <p>The fastest way to develop full-stack web apps with React & Node.js.</p>
  </div>
  <br />
  <!-- BADGES -->
  <div align=center>
    <a href="https://github.com/wasp-lang/wasp/blob/main/LICENSE"><img alt="license" src="https://img.shields.io/github/license/wasp-lang/wasp"></a>
    <a href="https://github.com/wasp-lang/wasp/releases/latest"><img alt="latest release" src="https://img.shields.io/github/v/release/wasp-lang/wasp"/></a>
    <a href="https://discord.gg/rzdnErX"><img alt="discord" src="https://img.shields.io/discord/686873244791210014?label=chat%20@%20discord"/></a>
  </div>
  <br />
  <!-- LINKS -->
  <div align=center>
    <a href="https://wasp.sh">Website</a>
    |
    <a href="https://wasp.sh/docs">Docs</a>
  </div>
  <div align=center>
    <a href="https://discord.gg/rzdnErX">Discord</a>
    |
    <a href="https://x.com/WaspLang">Twitter</a>
    |
    <a href="https://www.youtube.com/@wasplang">Youtube</a>
  </div>
  <div align=center>
    <a href="https://e44cy1h4s0q.typeform.com/to/EPJCwsMi">Deployed? Get swag! 👕</a>
  </div>
  <br />
  <!-- SWAG STORE -->
  <div align=center>
    <a href="https://commitgoods.com/collections/wasp?utm_source=github&amp;utm_medium=referral"><picture><source media="(prefers-color-scheme: dark)" srcset="https://cdn.shopify.com/s/files/1/0101/8752/files/commitgoods-badge-stacked-navy-dark.svg"><img src="https://cdn.shopify.com/s/files/1/0101/8752/files/commitgoods-badge-stacked-navy.svg" height="28" alt="Official merch on commitgoods.com"></picture></a>
  </div>
</div>

---

## What is Wasp?

Wasp (**W**eb **A**pplication **Sp**ecification) is a Rails-like framework for React, Node.js, and Prisma.
Build your app in a day and deploy it with a single CLI command!

### Why is Wasp awesome

- 🚀 **Quick start**: Due to its expressiveness, you can create and deploy a production-ready web app from scratch with very few lines of concise, consistent, declarative code.
- 😌 **No boilerplate**: By abstracting away complex full-stack features, there is less boilerplate code. That means less code to maintain and understand! It also means easier upgrades.
- 🔓 **No lock-in**: You can deploy the Wasp app anywhere you like. There is no lock-in into specific providers; you have complete control over the code (and can actually check it out in the `.wasp/` directory if you are interested).
- 🤖 **Perfect for AI by design**: Thanks to its high-level spec of the whole app, opinionated approach, built-in full-stack features, and tight integration of all parts of the stack, Wasp gives AI (agents) clear guardrails and structure, less boilerplate to manage, and better context management.

### Features

- [🔒 Full-stack Auth](https://wasp.sh/docs/features/auth/overview)
- [🖇️ RPC (Client <-> Server)](https://wasp.sh/docs/features/data/operations/overview)
- [🚀 Simple Deployment](https://wasp.sh/docs/deployment/methods/overview)
- [⚙ ️Jobs](https://wasp.sh/docs/features/jobs)
- [✉️ Email Sending](https://wasp.sh/docs/features/email)
- [🛟 Full-stack Type Safety](https://wasp.sh/docs/features/spec)
- ...

### Code example

A simple Wasp spec file in which you describe the high-level details of your web app:

```ts
// file: main.wasp.ts

import { app, page, query, route } from "@wasp/spec";

import { MainPage } from "./src/MainPage" with { type: "ref" }; // Your React code.
import { DashboardPage } from "./src/dashboard/DashboardPage" with { type: "ref" };
import { getTasks } from "./src/queries" with { type: "ref" }; // Your Node.js code.

export default app({
  name: "todoApp",
  wasp: { version: "^0.24.0" },
  title: "ToDo App",
  head: ["<link rel='icon' href='/favicon.ico' />"],
  auth: {
    // Full-stack auth out-of-the-box.
    userEntity: "User",
    methods: {
      email: {
        // ...
      },
      google: {
        // ...
      },
    },
    onAuthFailedRedirectTo: "/login",
  },
  spec: [
    route("RootRoute", "/", page(MainPage)),
    route(
      "DashboardRoute",
      "/dashboard",
      page(DashboardPage, {
        authRequired: true, // Limit access to logged-in users.
      }),
    ),
    query(getTasks, {
      entities: ["Task"], // Automatic cache invalidation.
    }),
  ],
});
```

And a Prisma schema for the database:

```prisma
// file: schema.prisma

model Task { // Your Prisma data model.
  id          Int     @id @default(autoincrement())
  description String
  isDone      Boolean @default(false)
}
```

The rest of the code you write in React / Node.js and reference from the `*.wasp.ts` files.

👉 Check out the [TodoApp example](/examples/tutorials/TodoApp) for a complete code example. 👈

### How it works

<img width="800px" src="https://user-images.githubusercontent.com/1536647/231472285-126679e5-ecce-4cbb-8579-eb3cd9ba95bf.png"/>

Given a simple `main.wasp.ts` specification file that describes the high-level details of your web app, and `.ts(x)`/`.css`/... source files with your unique logic, the Wasp compiler generates the whole source of your web app in the target stack: front-end, back-end and deployment.

This unique approach is what makes Wasp "smart" and gives it its superpowers!

For more information about Wasp, check the [**docs**](https://wasp.sh/docs).

## Get started

Run this to install Wasp on OSX/Linux/WSL(Win):

```sh
npm i -g @wasp/cli@latest
```

From there, follow the instructions to run your first app in less than a minute!

For a quick start, check out [this docs page](https://wasp.sh/docs/quick-start).

## Have a Wasp app deployed? - we will send you swag!

If you have a Wasp application running in production, we'd love to send some swag your way! Fill out [this form](https://e44cy1h4s0q.typeform.com/to/EPJCwsMi), and we'll make it happen.

You can also buy Wasp shirts, hoodies, mugs, and stickers at [commitgoods.com](https://commitgoods.com/collections/wasp?utm_source=github&utm_medium=referral).

## AI Agent Plugins

Wasp has official AI agent plugins to help you kickstart your next Wasp project. You can use them with your favorite AI-assisted coding tool (Cursor, Claude Code, etc.) to get a better result and development experience. Check out the [Wasp Agent Plugins](https://wasp.sh/docs/getting-started/agent-integration) page for more details.

## Project status

Currently, Wasp is in beta, with most features fully developed and functioning well.
However, we still have many improvements and additions in mind for the future, and we are continually working on them. As a result, you can expect numerous changes and improvements in the future.

Keep up with Wasp by following [our development roadmap](https://github.com/orgs/wasp-lang/projects/5).

While the idea is to support multiple web tech stacks in the future, we are currently focusing on a specific stack:
React + TanStack Query, Node.js + Express.js, and Prisma.

## Contributing

We welcome contributions! Small, obvious fixes (typos, broken links, docs corrections, small bugs where the fix is clear and comes with a test) are welcome directly as PRs.

For anything bigger (new features, refactors, changes in behavior), please talk to us first, in a [GitHub issue](https://github.com/wasp-lang/wasp/issues) or on [Discord](https://discord.wasp.run/wasp-dev), so we can agree on the approach before you write code.

Check out [CONTRIBUTING](CONTRIBUTING.md) for more details.

Even if you don't plan to submit any code, just joining the discussion on [Discord](https://discord.gg/rzdnErX) and giving your feedback is already great and helps a lot (motivates us and helps us figure out how to shape Wasp)!

You can also:

- ⭐️ Star this repo to show your interest/support.
- 📫 Stay updated by subscribing to our [email list](https://wasp.sh#signup).
- 👀 Check out the [development roadmap](https://github.com/orgs/wasp-lang/projects/5).

## Careers

Check our [careers](https://wasp-lang.notion.site/Wasp-Careers-59fd1682c80d446f92be5fa65cc17672) page for a list of currently open positions!

## Sponsors

<a href="https://github.com/michelwaechter"><img src="https://github.com/michelwaechter.png" width="50px" alt="michelwaechter" /></a> - Our first sponsor ever! Thanks so much, Michel ❤️, from the whole Wasp Team, for bravely going where nobody has been before :)!

<a href="https://github.com/shayneczyzewski"><img src="https://github.com/shayneczyzewski.png" width="50px" alt="shayneczyzewski" /></a> - Thanks, Shayne, for all the contributions you have made so far and for your continuous support!

<a href="https://github.com/velocity-one"><img src="https://github.com/velocity-one.png" width="50px" alt="VelocityOne" /></a> - Thanks, VelocityOne, for the generous donation!

<a href="https://github.com/ricdex"><img src="https://github.com/ricdex.png" width="50px" alt="ricdex" /></a> - We are thankful for your support, Ricardo, in this early stage of Wasp :)!

<a href="https://github.com/ThomasJonesUK"><img src="https://github.com/ThomasJonesUK.png" width="50px" alt="ThomasJonesUK" /></a> - Thanks, Thomas, for supporting Wasp :)!

<a href="https://github.com/Arukaito"><img src="https://github.com/Arukaito.png" width="50px" alt="Arukaito" /></a> - Our awesome sponsor again and again!

<a href="https://github.com/Case-E"><img src="https://github.com/Case-E.png" width="50px" alt="Case-E" /></a> - Big thanks for supporting us both via sponsorship and great suggestions!

### Past sponsors

<a href="https://github.com/MarianoMiguel"><img src="https://github.com/MarianoMiguel.png" width="50px" alt="MarianoMiguel" /></a>
<a href="https://github.com/Tech4Money"><img src="https://github.com/Tech4Money.png" width="50px" alt="Tech4Money" /></a>
<a href="https://github.com/haseeb-heaven"><img src="https://github.com/haseeb-heaven.png" width="50px" alt="haseeb-heaven" /></a>
