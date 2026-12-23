---
title: What's Wasp? A spec-driven full-stack framework
sidebar_label: What's Wasp?
description: Wasp is a spec-driven framework for full-stack web apps with React, Node.js and Prisma. Read a code example and find out when to use Wasp.
slug: /
---

import HowItWorksDiagram from '@site/src/components/HowItWorksDiagram'

# What's Wasp?

:::note
If you are looking for the installation instructions, check out the [Quick Start](./quick-start.md) section.
:::

We will give a brief overview of what Wasp is, how it works on a high level and when to use it.

## Wasp is a tool to build modern web applications

It is an opinionated way of building **full-stack web applications**. 
It handles all three major parts of a web application: **client** (front-end), **server** (back-end), and **database**.

### Works well with your existing stack

Wasp isn't trying to do everything at once but rather focuses on the complexity that arises from connecting all parts of the stack (client, server, database, deployment).

Wasp uses **React**, **Node.js**, and **Prisma** under the hood and relies on them to define web components, server queries, and actions.

### Wasp's secret sauce

At its core is the Wasp compiler, which takes the Wasp Spec and your JavaScript code and outputs the client app, server app, and deployment code.

<div className="figure-container">
  <HowItWorksDiagram />
</div>

A compiler that understands your code can do a lot for you. Define your app in the Wasp file and get:

- login and signup with Auth UI components,
- full-stack type safety,
- e-mail sending,
- async processing jobs,
- TanStack Query powered data fetching,
- security best practices,
- and more.

You don't need to write any code for these features. Wasp handles it for you 🤯 And what's even better, Wasp also maintains the code for you, so you don't have to worry about keeping up with the latest security best practices. As Wasp updates, so does your app.

## So what does the code look like?

Let's say you want to build a web app that allows users to **create and share their favorite recipes**.

Let's start with the `main.wasp.ts` file: it is the central spec file of your app, where you describe the app at a high level.

Let's give our app a title and let's immediately turn on the full-stack authentication via username and password:

```ts title="main.wasp.ts"
import { app } from "@wasp/spec";

export default app({
  // highlight-next-line
  name: "RecipeApp",
  wasp: { version: "{latestWaspVersion}" },
  title: "My Recipes",
  head: ["<link rel='icon' href='/favicon.ico' />"],
  // highlight-start
  auth: {
    methods: { usernameAndPassword: {} },
    onAuthFailedRedirectTo: "/login",
    userEntity: "User",
  },
  // highlight-end
  // ...
});
```

Let's then add the data models for your recipes. Wasp understands and uses the models from the `schema.prisma` file. We will want to have Users, and Users can own Recipes:

```prisma title="schema.prisma"
...

// Data models are defined using Prisma Schema Language.
model User {
  id          Int @id @default(autoincrement())
  recipes     Recipe[]
}

model Recipe {
  id          Int @id @default(autoincrement())
  title       String
  description String?
  userId      Int
  user        User @relation(fields: [userId], references: [id])
}
```

Next, let's define how to do something with these data models!

We do that by defining Operations, in this case, a Query `getRecipes` and an Action `addRecipe`,
which are in essence Node.js functions that execute on the server and can, thanks to Wasp, very easily be called from the client.

First, we define these Operations in our `main.wasp.ts` file, so Wasp knows about them and can "beef them up":

```ts title="main.wasp.ts"
import { action, app, query } from "@wasp/spec";
import {
  getRecipes,
  addRecipe,
} from "./src/recipe/operations" with { type: "ref" };

export default app({
  // ...
  spec: [
    // ...
    // Queries have automatic cache invalidation and are type-safe.
    // highlight-next-line
    query(getRecipes, { entities: ["Recipe"] }),
    // Actions are type-safe and can be used to perform side-effects.
    // highlight-next-line
    action(addRecipe, { entities: ["Recipe"] }),
  ],
});
```

... and then implement them in our JavaScript (or TypeScript) code (we show just the query here, using TypeScript):

```ts title="src/recipe/operations.ts"
// Wasp generates the types for you.
import { type GetRecipes } from "wasp/server/operations";
import { type Recipe } from "wasp/entities";
import { HttpError } from "wasp/errors";

export const getRecipes: GetRecipes<{}, Recipe[]> = async (_args, context) => {
  if (!context.user) {
    throw new HttpError(401);
  }

  // Prisma query
  return context.entities.Recipe.findMany({
    where: { user: { id: context.user.id } },
  });
};

export const addRecipe = // ...
```

Now we can very easily use these in our React components!

Finally, let's create the home page of our app. First, we define it in `main.wasp.ts`:

```ts title="main.wasp.ts"
import { app, page, route } from "@wasp/spec";
import { HomePage } from "./src/pages/HomePage" with { type: "ref" };

export default app({
  // ...
  spec: [
    // ...
    // highlight-start
    route(
      "HomeRoute",
      "/",
      page(HomePage, {
        authRequired: true, // Will send user to /login if not authenticated.
      }),
    ),
    // highlight-end
  ],
});
```

and then implement it as a React component in JS/TS (that calls the Operations we previously defined):

```tsx title="src/pages/HomePage.tsx"
import { useQuery, getRecipes } from "wasp/client/operations";
import { type AuthUser } from "wasp/auth";

export function HomePage({ user }: { user: AuthUser }) {
  // Due to full-stack type safety, `recipes` will be of type `Recipe[]` here.
  const { data: recipes, isLoading } = useQuery(getRecipes); // Calling our query here!

  if (isLoading) {
    return <div>Loading...</div>;
  }

  return (
    <div>
      <h1>Recipes</h1>
      <ul>
        {recipes
          ? recipes.map((recipe) => (
              <li key={recipe.id}>
                <div>{recipe.title}</div>
                <div>{recipe.description}</div>
              </li>
            ))
          : "No recipes defined yet!"}
      </ul>
    </div>
  );
}
```

And voila! We are listing all the recipes in our app 🎉!

This was just a quick example to give you a taste of what Wasp is. For a step-by-step tour through the most important Wasp features, check out the [Todo App tutorial](../tutorial/01-create.md).

:::note
Above, we skipped defining `/login` and `/signup` pages to keep the example a bit shorter, but those are very simple to do by using Wasp's [Auth UI feature](../features/auth/ui.md).
:::

## When to use Wasp

Wasp addresses the same core problems that typical web app frameworks do, and it, in a big way, [looks, swims, and quacks](https://en.wikipedia.org/wiki/Duck_test) like a web app framework.

### Best used for

- Building full-stack web apps (like e.g. Airbnb or Asana).
- Quickly starting a web app with industry best practices.
- To be used alongside a modern web dev stack (React and Node.js are currently supported).

### Avoid using Wasp for

- Building static/presentational websites.
- To be used as a no-code solution.
- To be a solve-it-all tool in a single language.

## Wasp is a spec-driven framework

Wasp does not match typical expectations of a web app framework: it is not just a set of libraries. 
You describe your app in the `main.wasp.ts` spec file, and the compiler uses that spec together with your React, Node.js, and Prisma code to generate the application structure and glue code.

This spec-driven approach lets Wasp focus on one purpose: **building modern web applications with 10x less code and less stack-specific knowledge**.
