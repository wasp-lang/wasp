# wasp/auth

Auth APIs you can use both on the client and on the server: the
[AuthUser](#authuser) type of the logged-in user, and helpers for
[reading auth data from a user entity object](https://wasp.sh/docs/features/auth/entities#getting-auth-data-from-the-user-object),
and [definePasswordValidationSchema](#definepasswordvalidationschema) for setting your own password
rules.

Only available if your app has
[auth](https://wasp.sh/docs/features/auth/overview) enabled.

## Type Aliases

### AuthUser {#authuser}

> **AuthUser** = [`UserEntity`](#userentity) & `object`

The logged-in user, as you receive it on the client (from
[useAuth](client/auth.md#useauth) or
the `user` prop of pages with `authRequired`) and on the server (as
`context.user` in Operations and APIs, and `socket.data.user` in
WebSockets).

Its shape depends on your app: it has all the fields you defined on your
user entity at the top level, and the auth-related data of each auth method
your app enables in the `identities` field. Wasp strips the hashed passwords
out of it.

#### Type Declaration

| Name | Type | Description |
| ------ | ------ | ------ |
| `getFirstProviderUserId()` | () => `string` \| `null` | Returns the first user ID that it finds for the user, or `null` if they don't have any. For example, if the user signed up with email, it returns their email. If they signed up with Google, it returns their Google ID. This is useful if you support multiple auth methods and you need _any_ ID that identifies the user in your app. |
| `identities` | [`AuthUserIdentities`](#authuseridentities) | - |

#### Examples

For a user that signed up with email, in an app with email and Google
auth, it looks like this:

```ts
const user = {
  // User data
  id: "cluqsex9500017cn7i2hwsg17",
  address: "Some address",

  // Auth methods specific data
  identities: {
    email: {
      id: "user@app.com",
      isEmailVerified: true,
      emailVerificationSentAt: "2024-04-08T10:06:02.204Z",
      passwordResetSentAt: null,
    },
    google: null,
  },
};
```

Typing the `user` prop of a page with `authRequired`:

```tsx
import type { AuthUser } from "wasp/auth";

export const AccountPage = ({ user }: { user: AuthUser }) => {
  const userId = user.getFirstProviderUserId();
  // ...
};
```

#### See

 - [Accessing the logged-in user](https://wasp.sh/docs/features/auth/overview#accessing-the-logged-in-user)
 - [Accessing user data](https://wasp.sh/docs/features/auth/entities#accessing-the-auth-fields)

## Functions

### definePasswordValidationSchema() {#definepasswordvalidationschema}

> **definePasswordValidationSchema**\<`Schema`\>(`schema`): `Schema`

Defines a Zod schema that new passwords must pass on signup and password
reset, replacing Wasp's default password rules.

It returns the schema unchanged, and only exists to make sure the schema
validates a string. Export the schema from a file in `src/` and pass it to
the `passwordValidationSchema` field of the `email` or `usernameAndPassword`
auth method in the app spec.

Wasp checks the schema on the server, and in the
[Auth UI](https://wasp.sh/docs/features/auth/ui) forms before they submit.

#### Type Parameters

##### Schema {#schema}

`Schema` *extends* [`PasswordValidationSchema`](#passwordvalidationschema)

#### Parameters

##### schema

`Schema`

A Zod schema for a string.

#### Returns

`Schema`

#### Example

```ts
// src/auth/password.ts
import * as z from "zod";
import { definePasswordValidationSchema } from "wasp/auth";

export const passwordValidationSchema = definePasswordValidationSchema(
  z
    .string()
    .min(12, "Password must be at least 12 characters")
    .regex(/\p{Lu}/u, "Password must contain an uppercase letter"),
);
```

#### See

[Custom password rules](https://wasp.sh/docs/features/auth/overview#custom-password-rules)

***

### getEmail() {#getemail}

> **getEmail**(`user`): `string` \| `null`

Returns the user's email if they signed up with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth, or `null`
otherwise.

#### Parameters

##### user

[`UserEntityWithAuth`](#userentitywithauth)

#### Returns

`string` \| `null`

#### Example

```ts
import { getEmail } from "wasp/auth";

const email = getEmail(task.user);
```

***

### getFirstProviderUserId() {#getfirstprovideruserid}

> **getFirstProviderUserId**(`user?`): `string` \| `null`

Returns the user's ID for one of their auth methods, or `null` if you don't
pass a user or they don't have any.

Works like the `getFirstProviderUserId` method of [AuthUser](#authuser), which
you can call instead if you have one.

#### Parameters

##### user?

[`UserEntityWithAuth`](#userentitywithauth)

#### Returns

`string` \| `null`

#### Example

```ts
import { getFirstProviderUserId } from "wasp/auth";

const userId = getFirstProviderUserId(task.user);
```

***

### getUsername() {#getusername}

> **getUsername**(`user`): `string` \| `null`

Returns the user's username if they signed up with
[Username & password](https://wasp.sh/docs/features/auth/username-and-pass/overview)
auth, or `null` otherwise.

#### Parameters

##### user

[`UserEntityWithAuth`](#userentitywithauth)

#### Returns

`string` \| `null`

#### Example

```ts
import { getUsername } from "wasp/auth";

const username = getUsername(task.user);
```

## Referenced Types

### AuthUserIdentities {#authuseridentities}

The user's auth data. It only has properties for the auth methods your app
enables. A property's value is `null` if the user doesn't have an identity
for that auth method, so check it before using it.

#### Example

```ts
if (user.identities.email !== null) {
  const email = user.identities.email.id;
  // ...
} else if (user.identities.google !== null) {
  const googleId = user.identities.google.id;
  // ...
}
```

#### Properties

##### discord? {#discord}

> `optional` **discord?**: \{ `id`: `string`; \} \| `null`

The user's [Discord](https://wasp.sh/docs/features/auth/social-auth/discord)
auth data.

###### Union Members

###### Type Literal

\{ `id`: `string`; \}

###### id

> **id**: `string`

The user's Discord ID.

***

`null`

##### email? {#email}

> `optional` **email?**: \{ `emailVerificationSentAt`: `string` \| `null`; `id`: `string`; `isEmailVerified`: `boolean`; `passwordResetSentAt`: `string` \| `null`; \} \| `null`

The user's [Email](https://wasp.sh/docs/features/auth/email/overview)
auth data.

###### Union Members

###### Type Literal

\{ `emailVerificationSentAt`: `string` \| `null`; `id`: `string`; `isEmailVerified`: `boolean`; `passwordResetSentAt`: `string` \| `null`; \}

###### emailVerificationSentAt

> **emailVerificationSentAt**: `string` \| `null`

Datetime when the email verification email was sent.

###### id

> **id**: `string`

The user's email address.

###### isEmailVerified

> **isEmailVerified**: `boolean`

`true` if the user has verified their email address.

###### passwordResetSentAt

> **passwordResetSentAt**: `string` \| `null`

Datetime when the last password reset email was sent.

***

`null`

##### github? {#github}

> `optional` **github?**: \{ `id`: `string`; \} \| `null`

The user's [GitHub](https://wasp.sh/docs/features/auth/social-auth/github)
auth data.

###### Union Members

###### Type Literal

\{ `id`: `string`; \}

###### id

> **id**: `string`

The user's GitHub ID.

***

`null`

##### google? {#google}

> `optional` **google?**: \{ `id`: `string`; \} \| `null`

The user's [Google](https://wasp.sh/docs/features/auth/social-auth/google)
auth data.

###### Union Members

###### Type Literal

\{ `id`: `string`; \}

###### id

> **id**: `string`

The user's Google ID.

***

`null`

##### keycloak? {#keycloak}

> `optional` **keycloak?**: \{ `id`: `string`; \} \| `null`

The user's [Keycloak](https://wasp.sh/docs/features/auth/social-auth/keycloak)
auth data.

###### Union Members

###### Type Literal

\{ `id`: `string`; \}

###### id

> **id**: `string`

The user's Keycloak ID.

***

`null`

##### microsoft? {#microsoft}

> `optional` **microsoft?**: \{ `id`: `string`; \} \| `null`

The user's
[Microsoft](https://wasp.sh/docs/features/auth/social-auth/microsoft)
auth data.

###### Union Members

###### Type Literal

\{ `id`: `string`; \}

###### id

> **id**: `string`

The user's Microsoft ID.

***

`null`

##### slack? {#slack}

> `optional` **slack?**: \{ `id`: `string`; \} \| `null`

The user's [Slack](https://wasp.sh/docs/features/auth/social-auth/slack)
auth data.

###### Union Members

###### Type Literal

\{ `id`: `string`; \}

###### id

> **id**: `string`

The user's Slack ID.

***

`null`

##### username? {#username}

> `optional` **username?**: \{ `id`: `string`; \} \| `null`

The user's
[Username & password](https://wasp.sh/docs/features/auth/username-and-pass/overview)
auth data.

###### Union Members

###### Type Literal

\{ `id`: `string`; \}

###### id

> **id**: `string`

The user's username.

***

`null`

***

### UserEntity {#userentity}

Your app's user entity: the Prisma model you set as `auth.userEntity` in
your app spec (usually `User`).

Wasp generates the real type from your Prisma schema, so it has the fields
you defined on that model.

***

### UserEntityAuthIdentity {#userentityauthidentity}

One of the auth identities in a [UserEntityWithAuth](#userentitywithauth).

#### Properties

##### providerName {#providername}

> **providerName**: `string`

The auth method's name, e.g. `"email"` or `"google"`.

##### providerUserId {#provideruserid}

> **providerUserId**: `string`

The user's ID for that auth method, e.g. their email or Google ID.

***

### PasswordValidationSchema {#passwordvalidationschema}

> **PasswordValidationSchema** = `z.ZodType`\<`string`, `string`\>

***

### UserEntityWithAuth {#userentitywithauth}

> **UserEntityWithAuth** = [`UserEntity`](#userentity) & `object`

A user entity object fetched with its `auth` relation, and the `auth`'s
`identities` relation, included. An [AuthUser](#authuser) doesn't have the `auth`
relation, so read its `identities` field instead.

For example, the `user` field of a `Task` you fetched with:

```ts
const tasks = await context.entities.Task.findMany({
  include: {
    user: {
      include: {
        auth: {
          include: {
            identities: {
              select: { providerName: true, providerUserId: true },
            },
          },
        },
      },
    },
  },
});
```

#### Type Declaration

| Name | Type |
| ------ | ------ |
| `auth` | \{ `identities`: [`UserEntityAuthIdentity`](#userentityauthidentity)[]; \} \| `null` |

#### See

[Including the user with other entities](https://wasp.sh/docs/features/auth/entities#including-the-user-with-other-entities)
