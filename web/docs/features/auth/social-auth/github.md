---
title: "GitHub auth in Wasp: login setup and user data"
sidebar_label: GitHub
description: Add GitHub login to a Wasp app, a good choice for developer apps. Create a GitHub App, set the client ID and secret, and request a scope to read emails.
---

import useBaseUrl from '@docusaurus/useBaseUrl';
import DefaultBehaviour from './_default-behaviour.md';
import OverrideIntro from './_override-intro.md';
import UsingAuthNote from './_using-auth-note.md';
import WaspFileStructureNote from './_wasp-file-structure-note.md';
import GetUserFieldsType from './_getuserfields-type.md';
import { CardLink } from '@site/src/components/CardLink';
import GithubData from '../entities/_github-data.md';
import AccessingUserDataNote from '../_accessing-user-data-note.md';
import SocialLoginClientPages from './_social-login-client-pages.md';

# GitHub

Wasp supports GitHub Authentication out of the box.
GitHub is a great external auth choice when you're building apps for developers, as most of them already have a GitHub account.

Letting your users log in using their GitHub accounts turns the signup process into a breeze.

Let's walk through enabling GitHub Authentication, explain some of the default settings, and show how to override them.

## Setting up GitHub Auth

Enabling GitHub Authentication comes down to a series of steps:

1. Enabling GitHub authentication in the Wasp file.
2. Adding the `User` entity.
3. Creating a GitHub OAuth app.
4. Adding the necessary Routes and Pages.
5. Using Auth UI components in our Pages.

<WaspFileStructureNote />

### 1. Adding GitHub Auth to Your Wasp File

Let's start by properly configuring the Auth object:

```ts title="main.wasp.ts"
import { app } from "@wasp/spec";

export default app({
  name: "myApp",
  wasp: { version: "{latestWaspVersion}" },
  title: "My App",
  head: ["<link rel='icon' href='/favicon.ico' />"],
  auth: {
    // highlight-next-line
    // 1. Specify the User entity  (we'll define it next)
    // highlight-next-line
    userEntity: "User",
    methods: {
      // highlight-next-line
      // 2. Enable GitHub Auth
      // highlight-next-line
      gitHub: {},
    },
    onAuthFailedRedirectTo: "/login",
  },
  // ...
});
```

### 2. Add the User Entity

Let's now define the `auth.userEntity` entity in the `schema.prisma` file:

```prisma title="schema.prisma"
// 3. Define the user entity
model User {
  // highlight-next-line
  id Int @id @default(autoincrement())
  // Add your own fields below
  // ...
}
```

### 3. Creating a GitHub App

To use GitHub as an authentication method, you'll first need to create a GitHub App and provide Wasp with your client key and secret. Here's how you do it:

1. Create a GitHub account if you do not already have one: https://github.com.
2. Create and configure a new GitHub App: https://github.com/settings/apps.

   ![GitHub App Screenshot 1](/img/docs/features/auth/social-auth/github/github-app-1.png)

3. We have to fill out **App name** and **Homepage URL** fields.
   Additionally we will add our authorization **Callback URL**s:
    - For development, put: `http://localhost:3001/auth/github/callback`.
    - Once you know your production URL you can add it via the **Add Callback URL** button, e.g. `https://your-server-url.com/auth/github/callback`.

   ![GitHub App Screenshot 2](/img/docs/features/auth/social-auth/github/github-app-2.png)

4. We will turn off the **Active** checkbox under the Webhook title, and then we can click **Create GitHub App**.

   ![GitHub App Screenshot 3](/img/docs/features/auth/social-auth/github/github-app-3.png)

5. Finally, we can click the **Generate a new client secret** button and then copy both **Client ID** and **Client secret**.

   ![GitHub App Screenshot 4](/img/docs/features/auth/social-auth/github/github-app-4.png)

### 4. Adding Environment Variables

Add these environment variables to the `.env.server` file at the root of your project (take their values from the previous step):

```bash title=".env.server"
GITHUB_CLIENT_ID=your-github-client-id
GITHUB_CLIENT_SECRET=your-github-client-secret
```

### 5. Adding the Necessary Routes and Pages

Let's define the necessary authentication Routes and Pages.

Add the following code to your `main.wasp.ts` file:

```ts title="main.wasp.ts"
import { app, page, route } from "@wasp/spec";
import { LoginPage } from "./src/pages/auth" with { type: "ref" };

export default app({
  // ...
  spec: [route("LoginRoute", "/login", page(LoginPage))],
});
```

We'll define the React components for these pages in the `src/pages/auth.{jsx,tsx}` file below.

### 6. Creating the Client Pages

<SocialLoginClientPages />

### Conclusion

Yay, we've successfully set up GitHub Auth! 🎉

![GitHub Auth](/img/docs/features/auth/social-auth/github/github.png)

Running <InlineWaspCommand command="wasp db migrate-dev" /> and <InlineWaspCommand command="wasp dev" /> should now give you a working app with authentication.
To see how to protect specific pages (i.e., hide them from non-authenticated users), read the docs on [using auth](../overview).

## Default Behaviour

Add `gitHub: {}` to the `auth.methods` object to use it with default settings.

```ts title="main.wasp.ts"
import { app } from "@wasp/spec";

export default app({
  name: "myApp",
  wasp: { version: "{latestWaspVersion}" },
  title: "My App",
  head: ["<link rel='icon' href='/favicon.ico' />"],
  auth: {
    userEntity: "User",
    methods: {
      // highlight-next-line
      gitHub: {},
    },
    onAuthFailedRedirectTo: "/login",
  },
  // ...
});
```

<DefaultBehaviour />

## Overrides

<OverrideIntro />

### Data Received From GitHub

We are using GitHub's API and its `/user` and `/user/emails` endpoints to get the user data.

:::info We combine the data from the two endpoints

You'll find the emails in the `emails` property in the object that you receive in `userSignupFields`.

This is because we combine the data from the `/user` and `/user/emails` endpoints **if you request the `user` or `user:email` scope in the `configFn` function.**

:::

The data we receive from GitHub on the `/user` endpoint looks something like this:

```json
{
  "login": "octocat",
  "id": 1,
  "name": "monalisa octocat",
  "avatar_url": "https://github.com/images/error/octocat_happy.gif",
  "gravatar_id": ""
  // ...
}
```

And the data from the `/user/emails` endpoint looks something like this:

```json
[
  {
    "email": "octocat@github.com",
    "verified": true,
    "primary": true,
    "visibility": "public"
  }
]
```

By default, you only receive the data from the `/user` endpoint. To also get the emails, set up both GitHub and Wasp:

1. Allow your GitHub App to read the emails. In its settings, go to **Permissions & events** and set **Account permissions** > **Email addresses** to **Read-only**.
2. Tell Wasp to fetch the emails by returning the `user:email` scope from the `configFn` function. If you do this without the permission from the first step, the login will fail.

   ```ts title="src/auth/github.ts" auto-js
   export function getConfig() {
     return {
       scopes: ["user:email"],
     };
   }
   ```

   ```ts title="main.wasp.ts"
   import { app } from "@wasp/spec";
   import { getConfig } from "./src/auth/github" with { type: "ref" };

   export default app({
     // ...
     auth: {
       // ...
       methods: {
         gitHub: {
           // highlight-next-line
           configFn: getConfig,
         },
       },
     },
   });
   ```

<small>
  For up-to-date info about the data received from GitHub, please refer to the [GitHub API documentation](https://docs.github.com/en/rest/users/users?apiVersion=2022-11-28#get-the-authenticated-user).
</small>

### Using the Data Received From GitHub

When a user logs in using a social login provider, the backend receives some data about the user.
Wasp lets you access this data inside the `userSignupFields` getters.

For example, the User entity can include a `displayName` field which you can set based on the details received from the provider:

```ts title="main.wasp.ts"
import { app } from "@wasp/spec";
import { userSignupFields } from "./src/auth/github" with { type: "ref" };

export default app({
  name: "myApp",
  wasp: { version: "{latestWaspVersion}" },
  title: "My App",
  head: ["<link rel='icon' href='/favicon.ico' />"],
  auth: {
    userEntity: "User",
    methods: {
      gitHub: {
        // highlight-next-line
        userSignupFields,
      },
    },
    onAuthFailedRedirectTo: "/login",
  },
  // ...
});
```

```prisma title="schema.prisma"
model User {
  id          Int    @id @default(autoincrement())
  username    String @unique
  displayName String
}

// ...
```

```ts title="src/auth/github.ts" auto-js
import { defineUserSignupFields } from "wasp/server/auth";

export const userSignupFields = defineUserSignupFields({
  username: () => "hardcoded-username",
  displayName: (data: any) => data.profile.name,
});
```

<GetUserFieldsType />

## Using Auth

<UsingAuthNote />

When you receive the `user` object [on the client or the server](../overview.md#accessing-the-logged-in-user), you'll be able to access the user's GitHub ID like this:

<GithubData />

<AccessingUserDataNote />

## API Reference

<CardLink
  to="../../../api/@wasp/spec#socialauthconfig"
  kind="api"
  title="SocialAuthConfig"
  description="All the options for the gitHub auth method."
/>

For the provider-specific behavior of the `configFn` and `userSignupFields` functions, check the [Overrides section](#overrides). For behavior common to all providers, check the [Social Auth Overview](./overview.md).
