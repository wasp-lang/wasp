---
title: "Discord auth in Wasp: login setup and user data"
sidebar_label: Discord
description: "Add Discord login to a Wasp app: create a Discord application with an OAuth2 redirect, set the client ID and secret, and read the user data Discord sends."
---

import useBaseUrl from '@docusaurus/useBaseUrl';
import DefaultBehaviour from './_default-behaviour.md';
import OverrideIntro from './_override-intro.md';
import OverrideExampleIntro from './_override-example-intro.md';
import UsingAuthNote from './_using-auth-note.md';
import WaspFileStructureNote from './_wasp-file-structure-note.md';
import GetUserFieldsType from './_getuserfields-type.md';
import { CardLink } from '@site/src/components/CardLink';
import DiscordData from '../entities/_discord-data.md';
import AccessingUserDataNote from '../_accessing-user-data-note.md';
import SocialLoginClientPages from './_social-login-client-pages.md';

# Discord

Wasp supports Discord Authentication out of the box.

Letting your users log in using their Discord accounts turns the signup process into a breeze.

Let's walk through enabling Discord Authentication, explain some of the default settings, and show how to override them.

## Setting up Discord Auth

Enabling Discord Authentication comes down to a series of steps:

1. Enabling Discord authentication in the Wasp file.
2. Adding the `User` entity.
3. Creating a Discord App.
4. Adding the necessary Routes and Pages.
5. Using Auth UI components in our Pages.

<WaspFileStructureNote />

### 1. Adding Discord Auth to Your Wasp File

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
      // 2. Enable Discord Auth
      // highlight-next-line
      discord: {},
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

### 3. Creating a Discord App

To use Discord as an authentication method, you'll first need to create a Discord App and provide Wasp with your client key and secret. Here's how you do it:

1. Log into your Discord account and navigate to: https://discord.com/developers/applications.
2. Select **New Application**.
3. Supply required information.

<img alt="Discord Applications Screenshot" src={useBaseUrl('img/docs/features/auth/social-auth/discord/integrations-discord-1.png')} width="400px" />

4. Go to the **OAuth2** tab on the sidebar and click **Add Redirect**.

- For development, put: `http://localhost:3001/auth/discord/callback`.
- Once you know on which URL your API server will be deployed, you can create a new app with that URL instead e.g. `https://your-server-url.com/auth/discord/callback`.

4. Hit **Save Changes**.
5. Hit **Reset Secret**.
6. Copy your Client ID and Client secret as you'll need them in the next step.

### 4. Adding Environment Variables

Add these environment variables to the `.env.server` file at the root of your project (take their values from the previous step):

```bash title=".env.server"
DISCORD_CLIENT_ID=your-discord-client-id
DISCORD_CLIENT_SECRET=your-discord-client-secret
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

Yay, we've successfully set up Discord Auth! 🎉

![Discord Auth](/img/docs/features/auth/social-auth/discord/discord.png)

Running <InlineWaspCommand command="wasp db migrate-dev" /> and <InlineWaspCommand command="wasp dev" /> should now give you a working app with authentication.
To see how to protect specific pages (i.e., hide them from non-authenticated users), read the docs on [using auth](../overview).

## Default Behaviour

Add `discord: {}` to the `auth.methods` object to use it with default settings.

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
      discord: {},
    },
    onAuthFailedRedirectTo: "/login",
  },
  // ...
});
```

<DefaultBehaviour />

## Overrides

<OverrideIntro />

### Data Received From Discord

We are using Discord's API and its `/users/@me` endpoint to get the user data.

Discord returns the `avatar` as a hash, and Wasp turns it into a full URL. The data you receive looks something like this:

```json
{
  "id": "80351110224678912",
  "username": "Nelly",
  "discriminator": "1337",
  "avatar": "https://cdn.discordapp.com/avatars/80351110224678912/8342729096ea3675442027381ff50dfe.png",
  "verified": true,
  "flags": 64,
  "banner": "06c16474723fe537c283b8efa61a30c8",
  "accent_color": 16711680,
  "premium_type": 1,
  "public_flags": 64,
  "avatar_decoration_data": {
    "sku_id": "1144058844004233369",
    "asset": "a_fed43ab12698df65902ba06727e20c0e"
  }
}
```

The fields you receive will depend on the scopes you requested. The default scope is set to `identify` only. If you want to get the email, you need to specify the `email` scope in the `configFn` function.

<small>
  For up-to-date info about the data received from Discord, please refer to the [Discord API documentation](https://discord.com/developers/docs/resources/user#user-object-user-structure).
</small>

### Using the Data Received From Discord

<OverrideExampleIntro />

```ts title="main.wasp.ts"
import { app } from "@wasp/spec";
import {
  getConfig,
  userSignupFields,
} from "./src/auth/discord" with { type: "ref" };

export default app({
  name: "myApp",
  wasp: { version: "{latestWaspVersion}" },
  title: "My App",
  head: ["<link rel='icon' href='/favicon.ico' />"],
  auth: {
    userEntity: "User",
    methods: {
      discord: {
        // highlight-next-line
        configFn: getConfig,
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

```ts title="src/auth/discord.ts" auto-js
import { defineUserSignupFields } from "wasp/server/auth";

export const userSignupFields = defineUserSignupFields({
  username: (data: any) => data.profile.global_name,
  avatarUrl: (data: any) => data.profile.avatar,
});

export function getConfig() {
  return {
    scopes: ["identify"],
  };
}
```

<GetUserFieldsType />

## Using Auth

<UsingAuthNote />

When you receive the `user` object [on the client or the server](../overview.md#accessing-the-logged-in-user), you'll be able to access the user's Discord ID like this:

<DiscordData />

<AccessingUserDataNote />

## API Reference

<CardLink
  to="../../../api/@wasp/spec#socialauthconfig"
  kind="api"
  title="SocialAuthConfig"
  description="All the options for the discord auth method."
/>

For the provider-specific behavior of the `configFn` and `userSignupFields` functions, check the [Overrides section](#overrides). For behavior common to all providers, check the [Social Auth Overview](./overview.md).
