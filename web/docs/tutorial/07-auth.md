---
title: "7. Adding authentication: Wasp tutorial"
sidebar_label: "7. Adding authentication"
description: "Add username and password auth to the Wasp Todo app: a User entity, login and signup pages, a protected main page, per-user tasks and a logout button."
---

import { ShowForTs, ShowForJs } from '@site/src/components/TsJsHelpers';
import { TutorialAction } from './TutorialAction';
import userInDbGif from './img/wasp_user_in_db.gif';
import dbDemonstrationGif from './img/wasp_db_demonstration.gif';

# 7. Adding authentication

Most modern apps need a way to create and authenticate users. Wasp makes this as easy as possible with its first-class auth support.

To add users to your app, you must:

- [ ] Create a `User` Entity.
- [ ] Tell Wasp to use the _Username and Password_ authentication.
- [ ] Add login and signup pages.
- [ ] Update the main page to require authentication.
- [ ] Add a relation between `User` and `Task` entities.
- [ ] Modify your Queries and Actions so users can only see and modify their tasks.
- [ ] Add a logout button.

## Creating a User Entity

Since Wasp manages authentication, it will create [the auth related entities](../features/auth/entities.md) for you in the background. Nothing to do here!

You must only add the `User` Entity to keep track of who owns which tasks:

<TutorialAction id="prisma-user" action="APPLY_PATCH">

```prisma title="schema.prisma"
// ...

model User {
  id Int @id @default(autoincrement())
}
```
</TutorialAction>

## Adding Auth to the Project

Auth needs the `lucia` package in your project, so install it:

<TutorialAction id="install-auth-packages" action="INSTALL_PACKAGES" packageSpecifiers="lucia@3" />

<PackageManagerCommand npm="npm install lucia@3" />

Next, tell Wasp to use full-stack [authentication](../features/auth/overview):

<TutorialAction id="wasp-file-auth" action="APPLY_PATCH">

```ts title="main.wasp.ts"
import { action, app, page, query, route } from "@wasp/spec";
import { MainPage } from "./src/MainPage" with { type: "ref" };
import { getTasks } from "./src/queries" with { type: "ref" };
import { createTask, updateTask } from "./src/actions" with { type: "ref" };

export default app({
  // ...
  // highlight-start
  auth: {
    // Tells Wasp which entity to use for storing users.
    userEntity: "User",
    methods: {
      // Enable username and password auth.
      usernameAndPassword: {},
    },
    // We'll see how this is used in a bit.
    onAuthFailedRedirectTo: "/login",
  },
  // highlight-end
  spec: [
    route("RootRoute", "/", page(MainPage)),
    query(getTasks, { entities: ["Task"] }),
    action(createTask, { entities: ["Task"] }),
    action(updateTask, { entities: ["Task"] }),
  ],
});
```
</TutorialAction>

Don't forget to update the database schema by running:

<TutorialAction id="migration-add-user" action="MIGRATE_DB" />

<WaspCommand command="wasp db migrate-dev" />

By doing this, Wasp will create:

- [Auth UI](../features/auth/ui) with login and signup forms.
- A `logout()` action.
- A `useAuth()` hook on the client.
- `context.user` for use in Queries and Actions.

:::info
Wasp also supports authentication using [email](../features/auth/email/overview) and social providers like [Google](../features/auth/social-auth/google), [GitHub](../features/auth/social-auth/github), [Discord](../features/auth/social-auth/discord), [Microsoft](../features/auth/social-auth/microsoft), [Slack](../features/auth/social-auth/slack), and [Keycloak](../features/auth/social-auth/keycloak).
:::

## Adding Login and Signup Pages

Wasp creates the login and signup forms for us, but we still need to define the pages to display those forms on. We'll start by declaring the pages in the Wasp file:

<TutorialAction id="wasp-file-auth-routes" action="APPLY_PATCH">

```ts title="main.wasp.ts"
import { action, app, page, query, route } from "@wasp/spec";
import { MainPage } from "./src/MainPage" with { type: "ref" };
// highlight-start
import { SignupPage } from "./src/SignupPage" with { type: "ref" };
import { LoginPage } from "./src/LoginPage" with { type: "ref" };
// highlight-end
import { getTasks } from "./src/queries" with { type: "ref" };
import { createTask, updateTask } from "./src/actions" with { type: "ref" };

export default app({
  // ...
  spec: [
    route("RootRoute", "/", page(MainPage)),
    // highlight-start
    route("SignupRoute", "/signup", page(SignupPage)),
    route("LoginRoute", "/login", page(LoginPage)),
    // highlight-end
    // ... existing queries and actions
  ],
});
```
</TutorialAction>

Great, Wasp now knows these pages exist!

Here's the React code for the pages you've just imported:

<TutorialAction id="login-page-initial" action="APPLY_PATCH">

```tsx title="src/LoginPage.tsx" auto-js
import { Link } from "react-router";
import { LoginForm } from "wasp/client/auth";
import "./Main.css";

export const LoginPage = () => {
  return (
    <main className="card">
      <LoginForm />
      <span>
        I don't have an account yet (<Link to="/signup">go to signup</Link>).
      </span>
    </main>
  );
};
```
</TutorialAction>

The signup page is very similar to the login page:

<TutorialAction id="signup-page-initial" action="APPLY_PATCH">

```tsx title="src/SignupPage.tsx" auto-js
import { Link } from "react-router";
import { SignupForm } from "wasp/client/auth";
import "./Main.css";

export const SignupPage = () => {
  return (
    <main className="card">
      <SignupForm />
      <span>
        I already have an account (<Link to="/login">go to login</Link>).
      </span>
    </main>
  );
};
```
</TutorialAction>

<ShowForTs>
  :::tip Type-safe links
  Since you are using TypeScript, you can benefit from using Wasp's type-safe `Link` component and the `routes` object. Check out [Navigating between pages](../features/pages-and-routes#link-component) for more details.
  :::
</ShowForTs>

## Update the Main Page to Require Auth

We don't want users who are not logged in to access the main page, because they won't be able to create any tasks. So let's make the page private by requiring the user to be logged in:

<TutorialAction id="wasp-file-auth-required" action="APPLY_PATCH">

```ts title="main.wasp.ts"
import { action, app, page, query, route } from "@wasp/spec";
import { MainPage } from "./src/MainPage" with { type: "ref" };
import { SignupPage } from "./src/SignupPage" with { type: "ref" };
import { LoginPage } from "./src/LoginPage" with { type: "ref" };
import { getTasks } from "./src/queries" with { type: "ref" };
import { createTask, updateTask } from "./src/actions" with { type: "ref" };

export default app({
  // ...
  spec: [
    route(
      "RootRoute",
      "/",
      page(MainPage, {
        // highlight-next-line
        authRequired: true,
      }),
    ),
    // ... existing routes, queries, and actions
  ],
});
```
</TutorialAction>

Now that auth is required for this page, unauthenticated users will be redirected to `/login`, as we specified with `auth.onAuthFailedRedirectTo`.

Additionally, when `authRequired` is `true`, the page's React component will be provided a `user` object as a prop.

<TutorialAction id="main-page-add-auth" action="APPLY_PATCH">

```tsx title="src/MainPage.tsx" auto-js
import type { AuthUser } from "wasp/auth";
// ... existing imports

// highlight-next-line
export const MainPage = ({ user }: { user: AuthUser }) => {
  const { data: tasks, isLoading, error } = useQuery(getTasks);

  // ...
};
```
</TutorialAction>

Ok, time to test this out. Navigate to the main page (`/`) of the app. You'll get redirected to `/login`, where you'll be asked to authenticate.

Since we just added users, you don't have an account yet. Go to the signup page and create one. You'll be sent back to the main page where you will now be able to see the TODO list!

Let's check out what the database looks like. Start the Prisma Studio:

<WaspCommand command="wasp db studio" />

<img alt="Database demonstration - password hashing" src={userInDbGif} className="tutorial-image" />

You'll notice that we now have a `User` entity in the database alongside the `Task` entity.

However, you will notice that if you try logging in as different users and creating some tasks, all users share the same tasks. That's because you haven't yet updated the queries and actions to have per-user tasks. Let's do that next.

<small>
  You might notice some extra Prisma models like `Auth`, `AuthIdentity` and `Session` that Wasp created for you. You don't need to care about these right now, but if you are curious, you can read more about them in [the data entities guide](../features/auth/entities.md).
</small>

## Defining a User-Task Relation

First, let's define a one-to-many relation between users and tasks (check the [Prisma docs on relations](https://www.prisma.io/docs/orm/v6/prisma-schema/data-model/relations)):

<TutorialAction id="prisma-connect-task-user" action="APPLY_PATCH">

```prisma title="schema.prisma"
// ...

model User {
  id    Int    @id @default(autoincrement())
  // highlight-next-line
  tasks Task[]
}

model Task {
  id          Int     @id @default(autoincrement())
  description String
  isDone      Boolean @default(false)
  // highlight-next-line
  user        User?   @relation(fields: [userId], references: [id])
  // highlight-next-line
  userId      Int?
}
```
</TutorialAction>

As always, you must migrate the database after changing the Entities:

<TutorialAction id="migration-connect-task-user" action="MIGRATE_DB" />
<WaspCommand command="wasp db migrate-dev" />

:::note
We made `user` and `userId` in `Task` optional (via `?`) because that allows us to keep the existing tasks, which don't have a user assigned, in the database.

This isn't recommended because it allows an unwanted state in the database (what is the purpose of the task not belonging to anybody?) and normally we would not make these fields optional.

Instead, we would do a data migration to take care of those tasks, even if it means just deleting them all. However, for this tutorial, for the sake of simplicity, we will stick with this.
:::

## Updating Operations to Check Authentication

Next, let's update the queries and actions to forbid access to non-authenticated users and to operate only on the currently logged-in user's tasks:

<TutorialAction id="query-add-auth" action="APPLY_PATCH">

```ts title="src/queries.ts" auto-js
import type { Task } from "wasp/entities";
// highlight-next-line
import { HttpError } from "wasp/errors";
import type { GetTasks } from "wasp/server/operations";

export const getTasks: GetTasks<void, Task[]> = async (args, context) => {
  // highlight-start
  if (!context.user) {
    throw new HttpError(401);
  }
  // highlight-end
  return context.entities.Task.findMany({
    // highlight-next-line
    where: { user: { id: context.user.id } },
    orderBy: { id: "asc" },
  });
};
```
</TutorialAction>

<TutorialAction id="action-add-auth" action="APPLY_PATCH">

```ts title="src/actions.ts" auto-js
import type { Task } from "wasp/entities";
// highlight-next-line
import { HttpError } from "wasp/errors";
import type { CreateTask, UpdateTask } from "wasp/server/operations";

type CreateTaskPayload = Pick<Task, "description">;

export const createTask: CreateTask<CreateTaskPayload, Task> = async (
  args,
  context,
) => {
  // highlight-start
  if (!context.user) {
    throw new HttpError(401);
  }
  // highlight-end
  return context.entities.Task.create({
    data: {
      description: args.description,
      // highlight-next-line
      user: { connect: { id: context.user.id } },
    },
  });
};

type UpdateTaskPayload = Pick<Task, "id" | "isDone">;

export const updateTask: UpdateTask<UpdateTaskPayload, Task> = async (
  { id, isDone },
  context,
) => {
  // highlight-start
  if (!context.user) {
    throw new HttpError(401);
  }
  // highlight-end
  return context.entities.Task.update({
    // highlight-next-line
    where: { id, user: { id: context.user.id } },
    data: {
      isDone: isDone,
    },
  });
};
```
</TutorialAction>

With these changes, each user should have a list of tasks that only they can see and edit.

Try playing around, adding a few users and some tasks for each of them. Then open the Prisma Studio:

<WaspCommand command="wasp db studio" />

<img alt="Database demonstration" src={dbDemonstrationGif} className="tutorial-image" />

You will see that each user has their tasks, just as we specified in our code!

## Logout Button

Last, but not least, let's add the logout functionality:

<TutorialAction id="main-page-add-logout" action="APPLY_PATCH">

```tsx title="src/MainPage.tsx" auto-js with-hole
import type { AuthUser } from "wasp/auth";
// highlight-next-line
import { logout } from "wasp/client/auth";
// ... existing imports

export const MainPage = ({ user }: { user: AuthUser }) => {
  // ...
  return (
    <>
      <header>
        <h1>
          <img src={Logo} alt="Wasp logo" />
          Todo App
        </h1>
        // highlight-next-line
        <button onClick={logout}>Logout</button>
      </header>
      <main>{$HOLE$}</main>
    </>
  );
};
```
</TutorialAction>

This is it! We have a working authentication system, and our Todo app is multi-user!

## What's Next?

We did it 🎉 You've followed along with this tutorial to create a basic Todo app with Wasp.

<ShowForJs>
  You can find the complete code for the JS version of the tutorial in [the TodoApp example on GitHub](https://github.com/wasp-lang/wasp/tree/release/examples/tutorials/TodoApp).
</ShowForJs>

<ShowForTs>
  You can find the complete code for the TS version of the tutorial in [the TodoAppTs example on GitHub](https://github.com/wasp-lang/wasp/tree/release/examples/tutorials/TodoAppTs).
</ShowForTs>

You should be ready to learn about more complicated features and go more in-depth with the features already covered. Scroll through the sidebar on the left side of the page to see every feature Wasp has to offer. Or, let your imagination run wild and start building your app! ✨

Looking for inspiration?

- Get a jump start on your next project with [Starter Templates](../getting-started/starter-templates).
- Check out our [official examples](https://github.com/wasp-lang/wasp/tree/release/examples).
- Make a real-time app with [Web Sockets](../features/websockets).

:::note
If you notice that some of the features you'd like to have are missing, or have any other kind of feedback, please write to us on [Discord](https://discord.gg/rzdnErX) or create an issue on [Github](https://github.com/wasp-lang/wasp), so we can learn which features to add/improve next 🙏

If you would like to contribute or help to build a feature, let us know! You can find more details on [contributing to Wasp](../contributing.md).
:::

Oh, and do [**subscribe to our newsletter**](/#signup)! We usually send one per month, and Matija does his best to unleash his creativity to make them engaging and fun to read :D!
