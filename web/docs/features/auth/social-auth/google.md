---
title: "Google auth in Wasp: login setup and user data"
sidebar_label: Google
description: "Add Google login to a Wasp app: create an OAuth client in Google Auth Platform, set the client ID and secret, then add the login page."
---

import useBaseUrl from '@docusaurus/useBaseUrl';
import DefaultBehaviour from './_default-behaviour.md';
import OverrideIntro from './_override-intro.md';
import OverrideExampleIntro from './_override-example-intro.md';
import UsingAuthNote from './_using-auth-note.md';
import WaspFileStructureNote from './_wasp-file-structure-note.md';
import GetUserFieldsType from './_getuserfields-type.md';
import { CardLink } from '@site/src/components/CardLink';
import GoogleData from '../entities/_google-data.md';
import AccessingUserDataNote from '../_accessing-user-data-note.md';
import SocialLoginClientPages from './_social-login-client-pages.md';

# Google

Wasp supports Google Authentication out of the box.
Google Auth is arguably the best external auth option, as most users on the web already have Google accounts.

Enabling it lets your users log in using their existing Google accounts, greatly simplifying the process and enhancing the user experience.

Let's walk through enabling Google authentication, explain some of the default settings, and show how to override them.

## Setting up Google Auth

Enabling Google Authentication comes down to a series of steps:

1. Enabling Google authentication in the Wasp file.
2. Adding the `User` entity.
3. Creating a Google OAuth app.
4. Adding the necessary Routes and Pages
5. Using Auth UI components in our Pages.

<WaspFileStructureNote />

### 1. Adding Google Auth to Your Wasp File

Let's start by properly configuring the Auth object:

```ts title="main.wasp.ts"
import { app } from "@wasp/spec"

export default app({
  name: "myApp",
  wasp: { version: "{latestWaspVersion}" },
  title: "My App",
  head: ["<link rel='icon' href='/favicon.ico' />"],
  auth: {
    // 1. Specify the User entity (we'll define it next)
    // highlight-next-line
    userEntity: "User",
    methods: {
      // 2. Enable Google Auth
      // highlight-next-line
      google: {}
    },
    onAuthFailedRedirectTo: "/login"
  },
  // ...
})
```

`userEntity` is explained in [the social auth overview](./overview.md#user-entity).

### 2. Adding the User Entity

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

### 3. Creating a Google OAuth App

To use Google as an authentication method, you'll first need to create a Google project and provide Wasp with your client key and secret. Here's how you do it:

1. Create a Google Cloud Platform account if you do not already have one: https://cloud.google.com/
2. Create and configure a new Google project here: https://console.cloud.google.com/projectcreate

    ![Google Console Screenshot 1](/img/docs/features/auth/social-auth/google/integrations-google-v2-1.png)

    ![Google Console Screenshot 2](/img/docs/features/auth/social-auth/google/integrations-google-v2-2.png)

3. Search for **Google Auth** in the top bar (1), click on **Google Auth Platform** (2). Then click on **Get Started** (3).

    ![Google Console Screenshot 3](/img/docs/features/auth/social-auth/google/integrations-google-v2-3.png)

    ![Google Console Screenshot 4](/img/docs/features/auth/social-auth/google/integrations-google-v2-4.png)

4. Fill out you app information. For the **Audience** field, we will go with **External**. When you're done, click **Create**.

    ![Google Console Screenshot 5](/img/docs/features/auth/social-auth/google/integrations-google-v2-5.png)

    ![Google Console Screenshot 6](/img/docs/features/auth/social-auth/google/integrations-google-v2-6.png)

5. You should now be in the **OAuth Overview** page. Click on **Create OAuth Client** (1).

    ![Google Console Screenshot 7](/img/docs/features/auth/social-auth/google/integrations-google-v2-7.png)

6. Fill out the form. These are the values for a typical Wasp application:

    | # | Field                    | Value                                        |
    | - | ------------------------ | -------------------------------------------- |
    | 1 | Application type         | Web application                              |
    | 2 | Name                     | (your wasp app name)                         |
    | 3 | Authorized redirect URIs | `http://localhost:3001/auth/google/callback` |

    :::note
    Once you know on which URL(s) your API server will be deployed, also add those URL(s) to the **Authorized redirect URIs**.\
    For example: `https://your-server-url.com/auth/google/callback`
    :::

    ![Google Console Screenshot 8](/img/docs/features/auth/social-auth/google/integrations-google-v2-8.png)

    Then click on **Create** (4).

7. You will see a box saying **OAuth client created**. Click on **OK**.

    ![Google Console Screenshot 9](/img/docs/features/auth/social-auth/google/integrations-google-v2-9.png)

8. Click on the name of your newly-created app.

    ![Google Console Screenshot 10](/img/docs/features/auth/social-auth/google/integrations-google-v2-10.png)

9. On the right-hand side, you will see your **Client ID** (1) and **Client secret** (2). **Copy them somewhere safe, as you will need them for your app.**

    ![Google Console Screenshot 11](/img/docs/features/auth/social-auth/google/integrations-google-v2-11.png)

    :::info
    These are the credentials your app will use to authenticate with Google. Do not share them anywhere publicly, as anyone with these credentials can impersonate your app and access user data.
    :::

10. Click on **Data Access** (1) in the left-hand menu, then click on **Add or remove scopes** (2). You should select `userinfo.profile` (3), and optionally `userinfo.email` (4), or any other scopes you want to use. Remember to click **Update** and **Save** when done.

    ![Google Console Screenshot 12](/img/docs/features/auth/social-auth/google/integrations-google-v2-12.png)

    ![Google Console Screenshot 13](/img/docs/features/auth/social-auth/google/integrations-google-v2-13.png)

11. Go to **Audience** (1) in the left-hand menu, and add any test users you want (2). This is useful for testing your app before going live. You can add any email addresses you want to test with.

    ![Google Console Screenshot 14](/img/docs/features/auth/social-auth/google/integrations-google-v2-14.png)

12. Finally, you can go to **Branding** (1) in the left-hand menu, and customize your app's branding in the Google login page. _This is optional_, but recommended if you want to make your app look more professional.

    ![Google Console Screenshot 15](/img/docs/features/auth/social-auth/google/integrations-google-v2-15.png)

### 4. Adding Environment Variables

Add these environment variables to the `.env.server` file at the root of your project (take their values from the previous step):

```bash title=".env.server"
GOOGLE_CLIENT_ID=your-google-client-id
GOOGLE_CLIENT_SECRET=your-google-client-secret
```

### 5. Adding the Necessary Routes and Pages

Let's define the necessary authentication Routes and Pages.

Add the following code to your `main.wasp.ts` file:

```ts title="main.wasp.ts"
import { app, page, route } from "@wasp/spec"
import { LoginPage } from "./src/pages/auth" with { type: "ref" }

export default app({
  // ...
  spec: [
    route("LoginRoute", "/login", page(LoginPage)),
  ],
})
```

We'll define the React components for these pages in the `src/pages/auth.{jsx,tsx}` file below.

### 6. Create the Client Pages

<SocialLoginClientPages />

### Conclusion

Yay, we've successfully set up Google Auth! 🎉

![Google Auth](/img/docs/features/auth/social-auth/google/google.png)

Running <InlineWaspCommand command="wasp db migrate-dev" /> and <InlineWaspCommand command="wasp dev" /> should now give you a working app with authentication.
To see how to protect specific pages (i.e., hide them from non-authenticated users), read the docs on [using auth](../overview).

## Default Behaviour

Add `google: {}` to the `auth.methods` object to use it with default settings:

```ts title="main.wasp.ts"
import { app } from "@wasp/spec"

export default app({
  name: "myApp",
  wasp: { version: "{latestWaspVersion}" },
  title: "My App",
  head: ["<link rel='icon' href='/favicon.ico' />"],
  auth: {
    userEntity: "User",
    methods: {
      // highlight-next-line
      google: {}
    },
    onAuthFailedRedirectTo: "/login"
  },
  // ...
})
```

<DefaultBehaviour />

## Overrides

<OverrideIntro />

### Data Received From Google

We are using Google's API and its `/userinfo` endpoint to fetch the user's data.

The data received from Google is an object which can contain the following fields:

```json
[
  "name",
  "given_name",
  "family_name",
  "email",
  "email_verified",
  "aud",
  "exp",
  "iat",
  "iss",
  "locale",
  "picture",
  "sub"
]
```

The fields you receive depend on the scopes you request. The default scope is set to `profile` only. If you want to get the user's email, you need to specify the `email` scope in the `configFn` function.

<small>
  For an up to date info about the data received from Google, please refer to the [Google API documentation](https://developers.google.com/identity/openid-connect/openid-connect#an-id-tokens-payload).
</small>

### Using the Data Received From Google

<OverrideExampleIntro />

```ts title="main.wasp.ts"
import { app } from "@wasp/spec"
import { getConfig, userSignupFields } from "./src/auth/google" with { type: "ref" }

export default app({
  name: "myApp",
  wasp: { version: "{latestWaspVersion}" },
  title: "My App",
  head: ["<link rel='icon' href='/favicon.ico' />"],
  auth: {
    userEntity: "User",
    methods: {
      google: {
        // highlight-next-line
        configFn: getConfig,
        // highlight-next-line
        userSignupFields
      }
    },
    onAuthFailedRedirectTo: "/login"
  },
  // ...
})
```

```prisma title="schema.prisma"
model User {
  id          Int    @id @default(autoincrement())
  username    String @unique
  displayName String
}

// ...
```

```ts title="src/auth/google.ts" auto-js
import { defineUserSignupFields } from "wasp/server/auth"

export const userSignupFields = defineUserSignupFields({
  username: () => "hardcoded-username",
  displayName: (data: any) => data.profile.name,
})

export function getConfig() {
  return {
    scopes: ["profile", "email"],
  }
}
```

<GetUserFieldsType />

## Using Auth

<UsingAuthNote />

When you receive the `user` object [on the client or the server](../overview.md#accessing-the-logged-in-user), you'll be able to access the user's Google ID like this:

<GoogleData />

<AccessingUserDataNote />

## API Reference

<CardLink
  to="../../../api/@wasp/spec#socialauthconfig"
  kind="api"
  title="SocialAuthConfig"
  description="All the options for the google auth method."
/>

For the provider-specific behavior of the `configFn` and `userSignupFields` functions, check the [Overrides section](#overrides). For behavior common to all providers, check the [Social Auth Overview](./overview.md).
