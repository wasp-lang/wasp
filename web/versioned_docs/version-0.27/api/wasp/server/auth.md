# wasp/server/auth

Server-side auth APIs: types for your
[auth hooks](https://wasp.sh/docs/features/auth/hooks), defining extra
signup fields, helpers for working with users' auth identities, the
validators Wasp uses in its default auth flows, and the OAuth clients of
your social auth providers. You can use the helpers and the validators in
[custom sign-up actions](https://wasp.sh/docs/features/auth/advanced/custom-auth-actions).

Only available if your app has
[auth](https://wasp.sh/docs/features/auth/overview) enabled. Some exports also
depend on the auth methods your app enables, as noted on each one.

Auth hooks work with all auth methods, unless noted otherwise. Wasp awaits
them if they're async, so the auth process waits for them to finish before
continuing. Wasp ignores their return values, except for
[OnBeforeOAuthRedirectHook](#onbeforeoauthredirecthook)'s.

## Type Aliases

### CreateUserResult {#createuserresult}

> **CreateUserResult** = [`UserEntity`](#userentity) & `object`

The user that [createUser](#createuser) creates: your user entity, with its `auth`
relation.

#### Type Declaration

| Name | Type | Description |
| ------ | ------ | ------ |
| `auth` | [`AuthEntity`](#authentity) \| `null` | The user's `Auth` entity. |

***

### EmailProviderData {#emailproviderdata}

> **EmailProviderData** = `object`

The data Wasp stores for a user's
[Email](https://wasp.sh/docs/features/auth/email/overview) auth identity.

#### See

[Accessing user data](https://wasp.sh/docs/features/auth/entities)

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-emailverificationsentat"></a> `emailVerificationSentAt` | `string` \| `null` |
| <a id="property-hashedpassword"></a> `hashedPassword` | `string` |
| <a id="property-isemailverified"></a> `isEmailVerified` | `boolean` |
| <a id="property-passwordresetsentat"></a> `passwordResetSentAt` | `string` \| `null` |

***

### GetPasswordResetEmailContentFn {#getpasswordresetemailcontentfn}

> **GetPasswordResetEmailContentFn** = (`params`) => [`EmailContent`](#emailcontent)

The type of the function that creates the content of the password reset
email, which you can set as
`auth.methods.email.passwordReset.getEmailContentFn`.

Only available with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth.

#### Parameters

##### params

<div className="api-nested">

###### passwordResetLink

`string`

</div>

#### Returns

[`EmailContent`](#emailcontent)

#### Example

```ts
import type { GetPasswordResetEmailContentFn } from "wasp/server/auth";

export const getPasswordResetEmailContent: GetPasswordResetEmailContentFn = ({
  passwordResetLink,
}) => ({
  subject: "Password reset",
  text: `Click the link below to reset your password: ${passwordResetLink}`,
  html: `
    <p>Click the link below to reset your password</p>
    <a href="${passwordResetLink}">Reset password</a>
  `,
});
```

#### See

[EmailFlowConfig](../../@wasp/spec.md#emailflowconfig)

***

### GetVerificationEmailContentFn {#getverificationemailcontentfn}

> **GetVerificationEmailContentFn** = (`params`) => [`EmailContent`](#emailcontent)

The type of the function that creates the content of the email
verification email, which you can set as
`auth.methods.email.emailVerification.getEmailContentFn`.

Only available with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth.

#### Parameters

##### params

<div className="api-nested">

###### verificationLink

`string`

</div>

#### Returns

[`EmailContent`](#emailcontent)

#### Example

```ts
import type { GetVerificationEmailContentFn } from "wasp/server/auth";

export const getVerificationEmailContent: GetVerificationEmailContentFn = ({
  verificationLink,
}) => ({
  subject: "Verify your email",
  text: `Click the link below to verify your email: ${verificationLink}`,
  html: `
    <p>Click the link below to verify your email</p>
    <a href="${verificationLink}">Verify email</a>
  `,
});
```

#### See

[EmailFlowConfig](../../@wasp/spec.md#emailflowconfig)

***

### OAuthData {#oauthdata}

> **OAuthData** = `object` & (\{ `providerName`: `"google"`; `tokens`: [`GoogleTokens`](#googletokens); \} \| \{ `providerName`: `"discord"`; `tokens`: [`DiscordTokens`](#discordtokens); \} \| \{ `providerName`: `"github"`; `tokens`: [`GitHubTokens`](#githubtokens); \} \| \{ `providerName`: `"keycloak"`; `tokens`: [`KeycloakTokens`](#keycloaktokens); \} \| \{ `providerName`: `"microsoft"`; `tokens`: [`MicrosoftEntraIdTokens`](#microsoftentraidtokens); \} \| \{ `providerName`: `"slack"`; `tokens`: [`SlackTokens`](#slacktokens); \})

The data of the OAuth flow, which Wasp passes to the `onAfterSignup` and
`onAfterLogin` hooks when the user authenticates with
[social auth](https://wasp.sh/docs/features/auth/social-auth/overview).

Besides `uniqueRequestId`, it has the following fields:

- `providerName`: the name of the OAuth provider the user authenticated
  with (e.g. `"google"`, `"github"`). It's one of the social auth providers
  your app enables.
- `tokens`: the OAuth tokens, which you can use to make requests to the
  provider's API on the user's behalf. Depending on the OAuth provider, the
  `tokens` object has different fields. For example, Google's has
  `accessToken`, `refreshToken`, `idToken`, and `accessTokenExpiresAt`.

#### Type Declaration

| Name | Type | Description |
| ------ | ------ | ------ |
| `uniqueRequestId` | `string` | The unique request ID of the OAuth flow (you might know it as the `state` parameter in OAuth). You can use it to get the data you saved in the `onBeforeOAuthRedirect` hook. |

#### Example

To access the provider-specific token fields, first narrow down the
`oauth` object's type by checking its `providerName`:

```ts
if (oauth && oauth.providerName === "google") {
  console.log(oauth.tokens.accessToken);
  //                  ^ Google-specific tokens are available here
  console.log(oauth.tokens.refreshToken);
  console.log(oauth.tokens.idToken);
  console.log(oauth.tokens.accessTokenExpiresAt);
}
```

#### See

[Refreshing the OAuth access token](https://wasp.sh/docs/features/auth/hooks#refreshing-the-oauth-access-token)

***

### OAuthProviderData {#oauthproviderdata}

> **OAuthProviderData** = `object`

The data Wasp stores for a user's
[social auth](https://wasp.sh/docs/features/auth/social-auth/overview)
identity. It's empty.

***

### OnAfterEmailVerifiedHook {#onafteremailverifiedhook}

> **OnAfterEmailVerifiedHook** = (`params`) => `void` \| `Promise`\<`void`\>

The type of the `onAfterEmailVerified` auth hook, which Wasp calls after a
user verifies their email. It runs every time a valid verification token is
submitted, so it can run more than once if the user opens the link again
while the token is valid.

Use it to react to the verification, e.g. by sending a welcome email or
syncing the user with a third-party service.

Only available with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth.

#### Parameters

##### params

[`OnAfterEmailVerifiedHookParams`](#onafteremailverifiedhookparams)

#### Returns

`void` \| `Promise`\<`void`\>

#### Example

```ts
import type { OnAfterEmailVerifiedHook } from "wasp/server/auth";
import { emailSender } from "wasp/server/email";

export const onAfterEmailVerified: OnAfterEmailVerifiedHook = async ({
  email,
}) => {
  await emailSender.send({
    from: {
      name: "John Doe",
      email: "john@doe.com",
    },
    to: email,
    subject: "Thank you for verifying your email!",
    text: `Your email ${email} has been successfully verified!`,
    html: `<p>Your email ${email} has been successfully verified!</p>`,
  });
};
```

#### See

[Executing code after a user verifies their email](https://wasp.sh/docs/features/auth/hooks#executing-code-after-a-user-verifies-their-email)

***

### OnAfterLoginHook {#onafterloginhook}

> **OnAfterLoginHook** = (`params`) => `void` \| `Promise`\<`void`\>

The type of the `onAfterLogin` auth hook, which Wasp calls after the user
logs in.

Use it to sync the user with a third-party service, or to update or
refresh the user's OAuth access token.

When using social auth, Wasp calls it before it creates the session. Wasp
creates the session quickly afterward, so it shouldn't make any difference in
practice.

#### Parameters

##### params

[`OnAfterLoginHookParams`](#onafterloginhookparams)

#### Returns

`void` \| `Promise`\<`void`\>

#### Example

```ts
import type { OnAfterLoginHook } from "wasp/server/auth";

export const onAfterLogin: OnAfterLoginHook = async ({
  providerId,
  user,
  oauth,
  prisma,
  req,
}) => {
  console.log("user object", user);

  // If this is an OAuth login, you can get the data you saved in the onBeforeOAuthRedirect hook
  if (oauth) {
    const id = oauth.uniqueRequestId;
    const data = someKindOfStore.get(id);
    if (data) {
      console.log("saved data for the ID", data);
    }
    someKindOfStore.delete(id);
  }
};
```

#### See

[Executing code after the user logs in](https://wasp.sh/docs/features/auth/hooks#executing-code-after-the-user-logs-in)

***

### OnAfterSignupHook {#onaftersignuphook}

> **OnAfterSignupHook** = (`params`) => `void` \| `Promise`\<`void`\>

The type of the `onAfterSignup` auth hook, which Wasp calls after it
creates the user.

Use it to send the user a welcome email, sync the user with a third-party
service, or store the OAuth access and refresh tokens in your database.

#### Parameters

##### params

[`OnAfterSignupHookParams`](#onaftersignuphookparams)

#### Returns

`void` \| `Promise`\<`void`\>

#### Example

```ts
import type { OnAfterSignupHook } from "wasp/server/auth";

export const onAfterSignup: OnAfterSignupHook = async ({
  providerId,
  user,
  oauth,
  prisma,
  req,
}) => {
  console.log("user object", user);

  // If this is an OAuth signup, you have access to the OAuth tokens and the uniqueRequestId
  if (oauth) {
    console.log("accessToken", oauth.tokens.accessToken);
    console.log("uniqueRequestId", oauth.uniqueRequestId);
  }
};
```

#### See

[Executing code after the user signs up](https://wasp.sh/docs/features/auth/hooks#executing-code-after-the-user-signs-up)

***

### OnBeforeLoginHook {#onbeforeloginhook}

> **OnBeforeLoginHook** = (`params`) => `void` \| `Promise`\<`void`\>

The type of the `onBeforeLogin` auth hook, which Wasp calls before it logs
the user in.

Use it to reject a user based on some criteria before they log in, by
throwing an `HttpError`.

#### Parameters

##### params

[`OnBeforeLoginHookParams`](#onbeforeloginhookparams)

#### Returns

`void` \| `Promise`\<`void`\>

#### Example

```ts
import { HttpError } from "wasp/errors";
import type { OnBeforeLoginHook } from "wasp/server/auth";

export const onBeforeLogin: OnBeforeLoginHook = async ({
  providerId,
  user,
  prisma,
  req,
}) => {
  if (
    providerId.providerName === "email" &&
    providerId.providerUserId === "some@email.com"
  ) {
    throw new HttpError(403, "You cannot log in with this email");
  }
};
```

#### See

[Executing code before the user logs in](https://wasp.sh/docs/features/auth/hooks#executing-code-before-the-user-logs-in)

***

### OnBeforeOAuthRedirectHook {#onbeforeoauthredirecthook}

> **OnBeforeOAuthRedirectHook** = (`params`) => \{ `url`: `URL`; \} \| `Promise`\<\{ `url`: `URL`; \}\>

The type of the `onBeforeOAuthRedirect` auth hook, which Wasp calls after
it generates the OAuth redirect URL, but before it redirects the user to
the OAuth provider.

Use it to save data (e.g. request query parameters) that you can use later
in the OAuth flow, in the `onAfterSignup` or `onAfterLogin` hooks, through
the `uniqueRequestId`.

Only available with
[social auth](https://wasp.sh/docs/features/auth/social-auth/overview).

#### Parameters

##### params

[`OnBeforeOAuthRedirectHookParams`](#onbeforeoauthredirecthookparams)

#### Returns

\{ `url`: `URL`; \} \| `Promise`\<\{ `url`: `URL`; \}\>

An object with the URL that Wasp redirects the user to, e.g. the
`url` the hook received.

#### Example

```ts
import type { OnBeforeOAuthRedirectHook } from "wasp/server/auth";

export const onBeforeOAuthRedirect: OnBeforeOAuthRedirectHook = async ({
  url,
  oauth,
  prisma,
  req,
}) => {
  // Saving query parameters for later use in onAfterSignup or onAfterLogin hooks
  const id = oauth.uniqueRequestId;
  someKindOfStore.set(id, req.query);

  return { url };
};
```

#### See

[Executing code before the OAuth redirect](https://wasp.sh/docs/features/auth/hooks#executing-code-before-the-oauth-redirect)

***

### OnBeforeSignupHook {#onbeforesignuphook}

> **OnBeforeSignupHook** = (`params`) => `void` \| `Promise`\<`void`\>

The type of the `onBeforeSignup` auth hook, which Wasp calls before it
creates the user.

Use it to reject a user based on some criteria before they sign up, by
throwing an `HttpError`.

#### Parameters

##### params

[`OnBeforeSignupHookParams`](#onbeforesignuphookparams)

#### Returns

`void` \| `Promise`\<`void`\>

#### Example

```ts
import { HttpError } from "wasp/errors";
import type { OnBeforeSignupHook } from "wasp/server/auth";

export const onBeforeSignup: OnBeforeSignupHook = async ({
  providerId,
  prisma,
  req,
}) => {
  const count = await prisma.user.count();
  if (count > 100) {
    throw new HttpError(403, "Too many users");
  }

  if (
    providerId.providerName === "email" &&
    providerId.providerUserId === "some@email.com"
  ) {
    throw new HttpError(403, "This email is not allowed");
  }
};
```

#### See

[Executing code before the user signs up](https://wasp.sh/docs/features/auth/hooks#executing-code-before-the-user-signs-up)

***

### ProviderId {#providerid-4}

> **ProviderId** = `object`

Uniquely identifies a user's auth identity: the auth method and the user's
ID for it. For example, the `"email"` provider with the user ID
`"test@test.com"`, or the `"google"` provider with the user ID
`"1234567890"`.

Wasp passes it to the `onBeforeSignup`, `onAfterSignup`, `onBeforeLogin`,
and `onAfterLogin` hooks. Create one with [createProviderId](#createproviderid).

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-providername"></a> `providerName` | [`ProviderName`](#providername-1) | The auth method's name (e.g. `"email"`, `"google"`, `"github"`). |
| <a id="property-provideruserid"></a> `providerUserId` | `string` | The user's unique ID in the provider's system (e.g. their email, Google ID, or GitHub ID). |

***

### ProviderName {#providername-1}

> **ProviderName** = keyof [`PossibleProviderData`](#possibleproviderdata)

The name of an auth method, as used in [ProviderId](#providerid-4).

***

### UsernameProviderData {#usernameproviderdata}

> **UsernameProviderData** = `object`

The data Wasp stores for a user's
[Username & password](https://wasp.sh/docs/features/auth/username-and-pass/overview)
auth identity.

#### See

[Accessing user data](https://wasp.sh/docs/features/auth/entities)

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-hashedpassword-1"></a> `hashedPassword` | `string` |

## Variables

### discord {#discord}

> `const` **discord**: [`OAuthProvider`](#oauthprovider)\<`"discord"`, [`DiscordOAuthClient`](#discordoauthclient)\>

The [Discord](https://wasp.sh/docs/features/auth/social-auth/discord) auth
provider, with the OAuth client Wasp uses for it.

Only available with Discord auth.

***

### github {#github}

> `const` **github**: [`OAuthProvider`](#oauthprovider)\<`"github"`, [`GitHubOAuthClient`](#githuboauthclient)\>

The [GitHub](https://wasp.sh/docs/features/auth/social-auth/github) auth
provider, with the OAuth client Wasp uses for it.

Only available with GitHub auth.

***

### google {#google}

> `const` **google**: [`OAuthProvider`](#oauthprovider)\<`"google"`, [`GoogleOAuthClient`](#googleoauthclient)\>

The [Google](https://wasp.sh/docs/features/auth/social-auth/google) auth
provider, with the OAuth client Wasp uses for it.

Only available with Google auth.

#### Example

Refreshing the user's access token:

```ts
import type { OnAfterLoginHook } from "wasp/server/auth";
import { google } from "wasp/server/auth";

export const onAfterLogin: OnAfterLoginHook = async ({ oauth }) => {
  if (
    oauth &&
    oauth.providerName === "google" &&
    oauth.tokens.refreshToken !== null
  ) {
    const newTokens = await google.oAuthClient.refreshAccessToken(
      oauth.tokens.refreshToken,
    );
    console.log("new tokens", newTokens);
  }
};
```

#### See

[Refreshing the OAuth access token](https://wasp.sh/docs/features/auth/hooks#refreshing-the-oauth-access-token)

***

### keycloak {#keycloak}

> `const` **keycloak**: [`OAuthProvider`](#oauthprovider)\<`"keycloak"`, [`KeycloakOAuthClient`](#keycloakoauthclient)\>

The [Keycloak](https://wasp.sh/docs/features/auth/social-auth/keycloak)
auth provider, with the OAuth client Wasp uses for it.

Only available with Keycloak auth.

***

### microsoft {#microsoft}

> `const` **microsoft**: [`OAuthProvider`](#oauthprovider)\<`"microsoft"`, [`MicrosoftEntraIdOAuthClient`](#microsoftentraidoauthclient)\>

The [Microsoft](https://wasp.sh/docs/features/auth/social-auth/microsoft)
auth provider, with the OAuth client Wasp uses for it.

Only available with Microsoft auth.

***

### slack {#slack}

> `const` **slack**: [`OAuthProvider`](#oauthprovider)\<`"slack"`, [`SlackOAuthClient`](#slackoauthclient)\>

The [Slack](https://wasp.sh/docs/features/auth/social-auth/slack) auth
provider, with the OAuth client Wasp uses for it.

Only available with Slack auth.

## Functions

### createEmailVerificationLink() {#createemailverificationlink}

> **createEmailVerificationLink**(`email`, `clientRoute`): `Promise`\<`string`\>

Creates a link that verifies the user's email. The link points to the
`clientRoute` of your app, with a `token` query parameter that expires in
30 minutes.

Only available with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth.

#### Parameters

##### email

`string`

The user's email.

##### clientRoute

`string`

The path of the client route that verifies the email
(e.g. `"/email-verification"`), where you use
[VerifyEmailForm](../client/auth.md#verifyemailform)
or call
[verifyEmail](../client/auth.md#verifyemail).

#### Returns

`Promise`\<`string`\>

The full verification link.

#### Example

```ts
import {
  createEmailVerificationLink,
  createProviderId,
  sendEmailVerificationEmail,
} from "wasp/server/auth";

// The normalized address, which is the one the link verifies.
const email = createProviderId("email", args.email).providerUserId;

const verificationLink = await createEmailVerificationLink(
  email,
  "/email-verification",
);
await sendEmailVerificationEmail(email, {
  from: {
    name: "My App Postman",
    email: "hello@itsme.com",
  },
  to: email,
  subject: "Verify your email",
  text: `Click the link below to verify your email: ${verificationLink}`,
  html: `
    <p>Click the link below to verify your email</p>
    <a href="${verificationLink}">Verify email</a>
  `,
});
```

***

### createPasswordResetLink() {#createpasswordresetlink}

> **createPasswordResetLink**(`email`, `clientRoute`): `Promise`\<`string`\>

Creates a link that lets the user reset their password. The link points to
the `clientRoute` of your app, with a `token` query parameter that expires
in 30 minutes.

Only available with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth.

#### Parameters

##### email

`string`

The user's email.

##### clientRoute

`string`

The path of the client route that resets the password
(e.g. `"/password-reset"`), where you use
[ResetPasswordForm](../client/auth.md#resetpasswordform)
or call
[resetPassword](../client/auth.md#resetpassword).

#### Returns

`Promise`\<`string`\>

The full password reset link.

***

### createProviderId() {#createproviderid}

> **createProviderId**(`providerName`, `providerUserId`): [`ProviderId`](#providerid-4)

Creates a [ProviderId](#providerid-4) that identifies a user's auth identity.

It normalizes the user ID: emails and usernames are case-insensitive, so it
lowercases them.

#### Parameters

##### providerName

keyof [`PossibleProviderData`](#possibleproviderdata)

The auth method's name, e.g. `"email"`.

##### providerUserId

`string`

The user's ID for the auth method, e.g. their email.

#### Returns

[`ProviderId`](#providerid-4)

#### Example

```ts
import { createProviderId } from "wasp/server/auth";

const providerId = createProviderId("email", "Test@Test.com");
// { providerName: "email", providerUserId: "test@test.com" }
```

***

### createUser() {#createuser}

> **createUser**(`providerId`, `serializedProviderData?`, `userFields?`): `Promise`\<[`CreateUserResult`](#createuserresult)\>

Creates a user with an auth identity.

It's a more convenient way to create the `User`, `Auth`, and
`AuthIdentity` entities than using Prisma's `User.create` directly.

#### Parameters

##### providerId

[`ProviderId`](#providerid-4)

The user's auth identity.

##### serializedProviderData?

`string`

The auth method's data for the user. Create
it with [sanitizeAndSerializeProviderData](#sanitizeandserializeproviderdata).

##### userFields?

\{\[`field`: `string`\]: `unknown`; \}

Any additional data you want to store on the user
entity.

#### Returns

`Promise`\<[`CreateUserResult`](#createuserresult)\>

#### Example

```ts
import {
  createProviderId,
  sanitizeAndSerializeProviderData,
  createUser,
} from "wasp/server/auth";

const providerId = createProviderId("username", args.username);
const providerData = await sanitizeAndSerializeProviderData<"username">({
  hashedPassword: args.password,
});

await createUser(providerId, providerData, {});

// This is equivalent to:
// await User.create({
//   data: {
//     auth: {
//       create: {
//         identities: {
//           create: {
//             providerName: "username",
//             providerUserId: providerId.providerUserId,
//             providerData,
//           },
//         },
//       },
//     },
//   },
// });
```

#### See

[Custom signup action](https://wasp.sh/docs/features/auth/entities#custom-signup-action)

***

### defineUserSignupFields() {#defineusersignupfields}

> **defineUserSignupFields**\<`T`\>(`fields`): `T`

Defines the extra fields Wasp saves on your user entity when a user signs
up, with the correct types.

Export its result and pass it as the `userSignupFields` option of an auth
method in your app spec (e.g. `auth.methods.usernameAndPassword.userSignupFields`).

The object's keys are the field names, and they need to exist on your user
entity. The values are functions that receive the data sent from the
client and return the value of the field. Wasp excludes the `password`
field from that data, so it isn't saved as plain text in the database;
Wasp's auth backend handles the password.

If the value the function received is invalid, the function should throw
an error. Wasp then rejects the signup with that error message.

For social auth providers, the functions don't receive client data. They
receive `{ profile }`, the user's profile from the provider; see
[each provider's docs](https://wasp.sh/docs/features/auth/social-auth/overview#using-the-users-provider-account-details).

#### Type Parameters

##### T {#t}

`T` *extends* [`UserSignupFields`](#usersignupfields)

#### Parameters

##### fields

`T`

The extra signup fields.

#### Returns

`T`

The same `fields` object, typed.

#### Examples

```ts
// main.wasp.ts
import { app } from "@wasp/spec";
import { userSignupFields } from "./src/auth/signup" with { type: "ref" };

export default app({
  // ...
  auth: {
    userEntity: "User",
    methods: {
      usernameAndPassword: {
        userSignupFields,
      },
    },
    onAuthFailedRedirectTo: "/login",
  },
});
```

```ts
// src/auth/signup.ts
import { defineUserSignupFields } from "wasp/server/auth";

export const userSignupFields = defineUserSignupFields({
  address: async (data) => {
    const address = data.address;
    if (typeof address !== "string") {
      throw new Error("Address is required");
    }
    if (address.length < 5) {
      throw new Error("Address must be at least 5 characters long");
    }
    return address;
  },
});
```

You can use any validation library in the functions, e.g. `zod`:

```ts
import { defineUserSignupFields } from "wasp/server/auth";
import * as z from "zod";

export const userSignupFields = defineUserSignupFields({
  address: (data) => {
    const AddressSchema = z
      .string({
        error: (issue) =>
          issue.input === undefined
            ? "Address is required"
            : "Address must be a string",
      })
      .min(10, "Address must be at least 10 characters long");
    const result = AddressSchema.safeParse(data.address);
    if (result.success === false) {
      throw new Error(result.error.issues[0].message);
    }
    return result.data;
  },
});
```

#### See

[Customizing the signup process](https://wasp.sh/docs/features/auth/overview#customizing-the-signup-process)

***

### ensurePasswordIsPresent() {#ensurepasswordispresent}

> **ensurePasswordIsPresent**(`args`): `void`

Checks that `args.password` is present, and throws an `HttpError` with
status 422 if it isn't.

#### Parameters

##### args

`object`

The data sent from the client.

#### Returns

`void`

#### Example

```ts
import {
  ensurePasswordIsPresent,
  ensureValidPassword,
  ensureValidUsername,
} from "wasp/server/auth";
import type { CustomSignup } from "wasp/server/operations";

export const customSignup: CustomSignup<
  { username: string; password: string },
  void
> = async (args, context) => {
  ensureValidUsername(args);
  ensurePasswordIsPresent(args);
  ensureValidPassword(args);
  // ...
};
```

***

### ensureTokenIsPresent() {#ensuretokenispresent}

> **ensureTokenIsPresent**(`args`): `void`

Checks that `args.token` is present, and throws an `HttpError` with status
422 if it isn't.

#### Parameters

##### args

`object`

The data sent from the client.

#### Returns

`void`

***

### ensureValidEmail() {#ensurevalidemail}

> **ensureValidEmail**(`args`): `void`

Checks that `args.email` is present and a valid email address, and throws
an `HttpError` with status 422 if it isn't.

Wasp's definition of a valid email address is the HTML5 one, widened to
support Unicode.

Only available with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth.

#### Parameters

##### args

`object`

The data sent from the client.

#### Returns

`void`

#### See

[Default validations](https://wasp.sh/docs/features/auth/overview#default-validations)

***

### ensureValidPassword() {#ensurevalidpassword}

> **ensureValidPassword**(`args`): `void`

Checks that `args.password` is a valid password, and throws an `HttpError`
with status 422 if it isn't.

A valid password passes your app's
[password validation schema](https://wasp.sh/docs/features/auth/overview#custom-password-rules).
Without one, it has at least 8 characters and contains a number.

#### Parameters

##### args

`object`

The data sent from the client.

#### Returns

`void`

#### See

[Default validations](https://wasp.sh/docs/features/auth/overview#default-validations)

***

### ensureValidUsername() {#ensurevalidusername}

> **ensureValidUsername**(`args`): `void`

Checks that `args.username` is present, and throws an `HttpError` with
status 422 if it isn't.

Only available with
[Username & password](https://wasp.sh/docs/features/auth/username-and-pass/overview)
auth.

#### Parameters

##### args

`object`

The data sent from the client.

#### Returns

`void`

#### See

[Default validations](https://wasp.sh/docs/features/auth/overview#default-validations)

***

### findAuthIdentity() {#findauthidentity}

> **findAuthIdentity**(`providerId`): `Promise`\<[`AuthIdentityEntity`](#authidentityentity) \| `null`\>

Finds the auth identity of a user.

#### Parameters

##### providerId

[`ProviderId`](#providerid-4)

The auth identity to find.

#### Returns

`Promise`\<[`AuthIdentityEntity`](#authidentityentity) \| `null`\>

The `AuthIdentity` entity, or `null` if it doesn't exist.

#### Example

```ts
import { HttpError } from "wasp/errors";
import { createProviderId, findAuthIdentity } from "wasp/server/auth";

const providerId = createProviderId("email", args.email);
const authIdentity = await findAuthIdentity(providerId);
if (!authIdentity) {
  throw new HttpError(400, "Unknown user");
}
```

***

### getProviderData() {#getproviderdata}

> **getProviderData**\<`PN`\>(`providerData`): `Omit`\<[`PossibleProviderData`](#possibleproviderdata)\[`PN`\], `"hashedPassword"`\>

Reads the auth method's data from an `AuthIdentity` entity's
`providerData` field, without the hashed password.

Pass the auth method's name as the type parameter to get the right type.

#### Type Parameters

##### PN {#pn}

`PN` *extends* keyof [`PossibleProviderData`](#possibleproviderdata)

#### Parameters

##### providerData

`string`

The `providerData` field of an `AuthIdentity` entity.

#### Returns

`Omit`\<[`PossibleProviderData`](#possibleproviderdata)\[`PN`\], `"hashedPassword"`\>

#### Example

```ts
import { getProviderData } from "wasp/server/auth";

const providerData = getProviderData<"email">(authIdentity.providerData);
if (providerData.isEmailVerified) {
  // ...
}
```

***

### getProviderDataWithPassword() {#getproviderdatawithpassword}

> **getProviderDataWithPassword**\<`PN`\>(`providerData`): [`PossibleProviderData`](#possibleproviderdata)\[`PN`\]

Works like [getProviderData](#getproviderdata), but it includes the hashed password. Use
it, for example, to read the data you pass to
[updateAuthIdentityProviderData](#updateauthidentityproviderdata).

#### Type Parameters

##### PN {#pn-1}

`PN` *extends* keyof [`PossibleProviderData`](#possibleproviderdata)

#### Parameters

##### providerData

`string`

The `providerData` field of an `AuthIdentity` entity.

#### Returns

[`PossibleProviderData`](#possibleproviderdata)\[`PN`\]

***

### isEmailResendAllowed() {#isemailresendallowed}

> **isEmailResendAllowed**\<`Field`\>(`fields`, `field`, `resendInterval?`): `object`

Checks if enough time has passed since Wasp sent the user an email, so you
can send it again. Use it to rate-limit sending emails.

Only available with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth.

#### Type Parameters

##### Field {#field}

`Field` *extends* `"emailVerificationSentAt"` \| `"passwordResetSentAt"`

#### Parameters

##### fields

\{ \[field in "emailVerificationSentAt" \| "passwordResetSentAt"\]: string \| null \}

The user's [EmailProviderData](#emailproviderdata).

##### field

`Field`

The field with the time the email was sent:
`"emailVerificationSentAt"` or `"passwordResetSentAt"`.

##### resendInterval?

`number`

The minimum time between emails, in milliseconds.
Defaults to 1 minute.

#### Returns

`object`

Whether you can resend the email (`isResendAllowed`), and if not,
how many seconds are left until you can (`timeLeft`).

| Name | Type |
| ------ | ------ |
| `isResendAllowed` | `boolean` |
| `timeLeft` | `number` |

#### Example

```ts
import { HttpError } from "wasp/errors";
import { getProviderData, isEmailResendAllowed } from "wasp/server/auth";

const providerData = getProviderData<"email">(authIdentity.providerData);
const { isResendAllowed, timeLeft } = isEmailResendAllowed(
  providerData,
  "passwordResetSentAt",
);
if (!isResendAllowed) {
  throw new HttpError(
    400,
    `Please wait ${timeLeft} seconds before trying again.`,
  );
}
```

***

### sanitizeAndSerializeProviderData() {#sanitizeandserializeproviderdata}

> **sanitizeAndSerializeProviderData**\<`PN`\>(`providerData`): `Promise`\<`string`\>

Prepares an auth method's data for saving in an `AuthIdentity` entity's
`providerData` field: hashes the password (if the data has a
`hashedPassword` field) and serializes the data as JSON.

Pass the auth method's name as the type parameter to get the right type.

#### Type Parameters

##### PN {#pn-2}

`PN` *extends* keyof [`PossibleProviderData`](#possibleproviderdata)

#### Parameters

##### providerData

[`PossibleProviderData`](#possibleproviderdata)\[`PN`\]

The auth method's data, with the plain-text password in
the `hashedPassword` field.

#### Returns

`Promise`\<`string`\>

The serialized data, to pass to [createUser](#createuser).

#### Example

```ts
import { sanitizeAndSerializeProviderData } from "wasp/server/auth";

const providerData = await sanitizeAndSerializeProviderData<"email">({
  hashedPassword: args.password,
  isEmailVerified: false,
  emailVerificationSentAt: null,
  passwordResetSentAt: null,
});
```

***

### sendEmailVerificationEmail() {#sendemailverificationemail}

> **sendEmailVerificationEmail**(`email`, `content`): `Promise`\<`void`\>

Sends the email verification email to a user, and saves when it was sent
(in the `emailVerificationSentAt` field of their [EmailProviderData](#emailproviderdata)).

It sends the email in the background: it doesn't wait for it to be sent,
and it logs any errors sending it.

Only available with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth.

#### Parameters

##### email

`string`

The email of the user. It throws an error if there's no user
with that email.

##### content

[`Email`](email.md#email)

The email to send. Create its verification link with
[createEmailVerificationLink](#createemailverificationlink).

#### Returns

`Promise`\<`void`\>

***

### sendPasswordResetEmail() {#sendpasswordresetemail}

> **sendPasswordResetEmail**(`email`, `content`): `Promise`\<`void`\>

Sends the password reset email to a user, and saves when it was sent (in
the `passwordResetSentAt` field of their [EmailProviderData](#emailproviderdata)). It sends
the email in the background, like [sendEmailVerificationEmail](#sendemailverificationemail).

Only available with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth.

#### Parameters

##### email

`string`

The email of the user. It throws an error if there's no user
with that email.

##### content

[`Email`](email.md#email)

The email to send. Create its password reset link with
[createPasswordResetLink](#createpasswordresetlink).

#### Returns

`Promise`\<`void`\>

***

### updateAuthIdentityProviderData() {#updateauthidentityproviderdata}

> **updateAuthIdentityProviderData**\<`PN`\>(`providerId`, `existingProviderData`, `providerDataUpdates`): `Promise`\<[`AuthIdentityEntity`](#authidentityentity)\>

Updates the auth method's data of a user's auth identity.

It hashes the password if you update the `hashedPassword` field, so pass
the new password **not hashed**.

#### Type Parameters

##### PN {#pn-3}

`PN` *extends* keyof [`PossibleProviderData`](#possibleproviderdata)

#### Parameters

##### providerId

[`ProviderId`](#providerid-4)

The auth identity to update.

##### existingProviderData

[`PossibleProviderData`](#possibleproviderdata)\[`PN`\]

The identity's current data. Wasp replaces the
stored data with this data plus the updates, so read it with
[getProviderDataWithPassword](#getproviderdatawithpassword) to keep the hashed password.

##### providerDataUpdates

`Partial`\<[`PossibleProviderData`](#possibleproviderdata)\[`PN`\]\>

The fields to update.

#### Returns

`Promise`\<[`AuthIdentityEntity`](#authidentityentity)\>

The updated `AuthIdentity` entity.

#### Example

```ts
import { HttpError } from "wasp/errors";
import {
  createProviderId,
  findAuthIdentity,
  updateAuthIdentityProviderData,
  getProviderDataWithPassword,
} from "wasp/server/auth";
import type { UpdatePassword } from "wasp/server/operations";

export const updatePassword: UpdatePassword<
  { email: string; password: string },
  void
> = async (args, context) => {
  const providerId = createProviderId("email", args.email);
  const authIdentity = await findAuthIdentity(providerId);
  if (!authIdentity) {
    throw new HttpError(400, "Unknown user");
  }

  const providerData = getProviderDataWithPassword<"email">(
    authIdentity.providerData,
  );

  // Updates the password and hashes it automatically.
  await updateAuthIdentityProviderData(providerId, providerData, {
    hashedPassword: args.password,
  });
};
```

#### See

[Password hashing](https://wasp.sh/docs/features/auth/overview#password-hashing)

## Referenced Types

### AuthEntity {#authentity}

Wasp's `Auth` entity, which connects a user to their auth identities.

#### See

[The `Auth` entity](https://wasp.sh/docs/features/auth/entities#entities-explained)

#### Properties

##### id {#id}

> **id**: `string`

The `Auth` entity's ID.

***

### AuthIdentityEntity {#authidentityentity}

Wasp's `AuthIdentity` entity, which stores a user's data for one auth
method.

#### See

[The `AuthIdentity` entity](https://wasp.sh/docs/features/auth/entities#entities-explained)

#### Properties

##### authId {#authid}

> **authId**: `string`

The ID of the `Auth` entity this identity belongs to.

##### providerData {#providerdata}

> **providerData**: `string`

The auth method's data for the user, serialized as JSON. Use
[getProviderData](#getproviderdata) to read it.

##### providerName {#providername}

> **providerName**: `string`

The auth method's name, e.g. `"email"` or `"google"`.

##### providerUserId {#provideruserid}

> **providerUserId**: `string`

The user's ID for the auth method, e.g. their email or Google ID.

***

### AuthorizationURLOptions {#authorizationurloptions}

The parameters for creating an authorization URL.

#### Properties

##### scopes? {#scopes}

> `optional` **scopes?**: `string`[]

The OAuth scopes to request.

***

### CommonAuthHookParams {#commonauthhookparams}

The input all auth hooks receive.

#### Extended by

- [`OnBeforeSignupHookParams`](#onbeforesignuphookparams)
- [`OnAfterSignupHookParams`](#onaftersignuphookparams)
- [`OnAfterEmailVerifiedHookParams`](#onafteremailverifiedhookparams)
- [`OnBeforeOAuthRedirectHookParams`](#onbeforeoauthredirecthookparams)
- [`OnBeforeLoginHookParams`](#onbeforeloginhookparams)
- [`OnAfterLoginHookParams`](#onafterloginhookparams)

#### Properties

##### prisma {#prisma}

> **prisma**: [`PrismaClient`](../server.md#prismaclient)

The Prisma client instance, which you can use to query your database.
It's the same as `prisma` from `wasp/server`.

##### req {#req}

> **req**: `Request`

The [Express request object](https://expressjs.com/en/api.html#req) of
the request that triggered the hook, from which you can access the
request headers, cookies, etc.

***

### DiscordOAuthClient {#discordoauthclient}

Arctic's OAuth client for Discord.

#### Methods

##### createAuthorizationURL() {#createauthorizationurl}

> **createAuthorizationURL**(`state`, `options?`): `Promise`\<`URL`\>

###### Parameters

###### state

`string`

###### options?

[`AuthorizationURLOptions`](#authorizationurloptions)

###### Returns

`Promise`\<`URL`\>

##### refreshAccessToken() {#refreshaccesstoken}

> **refreshAccessToken**(`refreshToken`): `Promise`\<[`DiscordTokens`](#discordtokens)\>

###### Parameters

###### refreshToken

`string`

###### Returns

`Promise`\<[`DiscordTokens`](#discordtokens)\>

##### validateAuthorizationCode() {#validateauthorizationcode}

> **validateAuthorizationCode**(`code`): `Promise`\<[`DiscordTokens`](#discordtokens)\>

###### Parameters

###### code

`string`

###### Returns

`Promise`\<[`DiscordTokens`](#discordtokens)\>

***

### DiscordTokens {#discordtokens}

The OAuth tokens Discord returns.

#### Properties

##### accessToken {#accesstoken}

> **accessToken**: `string`

##### accessTokenExpiresAt {#accesstokenexpiresat}

> **accessTokenExpiresAt**: `Date`

##### refreshToken {#refreshtoken}

> **refreshToken**: `string`

***

### GitHubOAuthClient {#githuboauthclient}

Arctic's OAuth client for GitHub.

#### Methods

##### createAuthorizationURL() {#createauthorizationurl-1}

> **createAuthorizationURL**(`state`, `options?`): `Promise`\<`URL`\>

###### Parameters

###### state

`string`

###### options?

[`AuthorizationURLOptions`](#authorizationurloptions)

###### Returns

`Promise`\<`URL`\>

##### validateAuthorizationCode() {#validateauthorizationcode-1}

> **validateAuthorizationCode**(`code`): `Promise`\<[`GitHubTokens`](#githubtokens)\>

###### Parameters

###### code

`string`

###### Returns

`Promise`\<[`GitHubTokens`](#githubtokens)\>

***

### GitHubTokens {#githubtokens}

The OAuth tokens GitHub returns.

#### Properties

##### accessToken {#accesstoken-1}

> **accessToken**: `string`

***

### GoogleOAuthClient {#googleoauthclient}

Arctic's OAuth client for Google.

#### Methods

##### createAuthorizationURL() {#createauthorizationurl-2}

> **createAuthorizationURL**(`state`, `codeVerifier`, `options?`): `Promise`\<`URL`\>

###### Parameters

###### state

`string`

###### codeVerifier

`string`

###### options?

[`AuthorizationURLOptions`](#authorizationurloptions)

###### Returns

`Promise`\<`URL`\>

##### refreshAccessToken() {#refreshaccesstoken-1}

> **refreshAccessToken**(`refreshToken`): `Promise`\<[`GoogleRefreshedTokens`](#googlerefreshedtokens)\>

###### Parameters

###### refreshToken

`string`

###### Returns

`Promise`\<[`GoogleRefreshedTokens`](#googlerefreshedtokens)\>

##### validateAuthorizationCode() {#validateauthorizationcode-2}

> **validateAuthorizationCode**(`code`, `codeVerifier`): `Promise`\<[`GoogleTokens`](#googletokens)\>

###### Parameters

###### code

`string`

###### codeVerifier

`string`

###### Returns

`Promise`\<[`GoogleTokens`](#googletokens)\>

***

### GoogleRefreshedTokens {#googlerefreshedtokens}

The OAuth tokens Google returns when refreshing the access token.

#### Properties

##### accessToken {#accesstoken-2}

> **accessToken**: `string`

##### accessTokenExpiresAt {#accesstokenexpiresat-1}

> **accessTokenExpiresAt**: `Date`

***

### GoogleTokens {#googletokens}

The OAuth tokens Google returns.

#### Properties

##### accessToken {#accesstoken-3}

> **accessToken**: `string`

##### accessTokenExpiresAt {#accesstokenexpiresat-2}

> **accessTokenExpiresAt**: `Date`

##### idToken {#idtoken}

> **idToken**: `string`

##### refreshToken {#refreshtoken-1}

> **refreshToken**: `string` \| `null`

***

### KeycloakOAuthClient {#keycloakoauthclient}

Arctic's OAuth client for Keycloak.

#### Methods

##### createAuthorizationURL() {#createauthorizationurl-3}

> **createAuthorizationURL**(`state`, `codeVerifier`, `options?`): `Promise`\<`URL`\>

###### Parameters

###### state

`string`

###### codeVerifier

`string`

###### options?

[`AuthorizationURLOptions`](#authorizationurloptions)

###### Returns

`Promise`\<`URL`\>

##### refreshAccessToken() {#refreshaccesstoken-2}

> **refreshAccessToken**(`refreshToken`): `Promise`\<[`KeycloakTokens`](#keycloaktokens)\>

###### Parameters

###### refreshToken

`string`

###### Returns

`Promise`\<[`KeycloakTokens`](#keycloaktokens)\>

##### validateAuthorizationCode() {#validateauthorizationcode-3}

> **validateAuthorizationCode**(`code`, `codeVerifier`): `Promise`\<[`KeycloakTokens`](#keycloaktokens)\>

###### Parameters

###### code

`string`

###### codeVerifier

`string`

###### Returns

`Promise`\<[`KeycloakTokens`](#keycloaktokens)\>

***

### KeycloakTokens {#keycloaktokens}

The OAuth tokens Keycloak returns.

#### Properties

##### accessToken {#accesstoken-4}

> **accessToken**: `string`

##### accessTokenExpiresAt {#accesstokenexpiresat-3}

> **accessTokenExpiresAt**: `Date`

##### idToken {#idtoken-1}

> **idToken**: `string`

##### refreshToken {#refreshtoken-2}

> **refreshToken**: `string` \| `null`

##### refreshTokenExpiresAt {#refreshtokenexpiresat}

> **refreshTokenExpiresAt**: `Date` \| `null`

***

### MicrosoftEntraIdOAuthClient {#microsoftentraidoauthclient}

Arctic's OAuth client for Microsoft Entra ID.

#### Methods

##### createAuthorizationURL() {#createauthorizationurl-4}

> **createAuthorizationURL**(`state`, `codeVerifier`, `options?`): `Promise`\<`URL`\>

###### Parameters

###### state

`string`

###### codeVerifier

`string`

###### options?

[`AuthorizationURLOptions`](#authorizationurloptions)

###### Returns

`Promise`\<`URL`\>

##### refreshAccessToken() {#refreshaccesstoken-3}

> **refreshAccessToken**(`refreshToken`): `Promise`\<[`MicrosoftEntraIdTokens`](#microsoftentraidtokens)\>

###### Parameters

###### refreshToken

`string`

###### Returns

`Promise`\<[`MicrosoftEntraIdTokens`](#microsoftentraidtokens)\>

##### validateAuthorizationCode() {#validateauthorizationcode-4}

> **validateAuthorizationCode**(`code`, `codeVerifier`): `Promise`\<[`MicrosoftEntraIdTokens`](#microsoftentraidtokens)\>

###### Parameters

###### code

`string`

###### codeVerifier

`string`

###### Returns

`Promise`\<[`MicrosoftEntraIdTokens`](#microsoftentraidtokens)\>

***

### MicrosoftEntraIdTokens {#microsoftentraidtokens}

The OAuth tokens Microsoft Entra ID returns.

#### Properties

##### accessToken {#accesstoken-5}

> **accessToken**: `string`

##### accessTokenExpiresAt {#accesstokenexpiresat-4}

> **accessTokenExpiresAt**: `Date`

##### idToken {#idtoken-2}

> **idToken**: `string`

##### refreshToken {#refreshtoken-3}

> **refreshToken**: `string` \| `null`

***

### OAuthProvider {#oauthprovider}

A social auth provider, with the OAuth client Wasp uses for it.

#### Type Parameters

##### Id {#id-1}

`Id` *extends* `string`

##### OAuthClient {#oauthclient}

`OAuthClient`

#### Properties

##### displayName {#displayname}

> **displayName**: `string`

The provider's name, e.g. `"Google"`.

##### id {#id-2}

> **id**: `Id`

The provider's ID, e.g. `"google"`.

##### oAuthClient {#oauthclient-1}

> **oAuthClient**: `OAuthClient`

The provider's OAuth client, from the [Arctic](https://v1.arcticjs.dev/)
library. You can use it e.g. to
[refresh the user's access token](https://wasp.sh/docs/features/auth/hooks#refreshing-the-oauth-access-token),
if the provider supports it.

***

### OnAfterEmailVerifiedHookParams {#onafteremailverifiedhookparams}

The input of the [`onAfterEmailVerified`](#onafteremailverifiedhook)
hook.

#### Extends

- [`CommonAuthHookParams`](#commonauthhookparams)

#### Properties

##### email {#email}

> **email**: `string`

The user's verified email address.

##### prisma {#prisma-1}

> **prisma**: [`PrismaClient`](../server.md#prismaclient)

The Prisma client instance, which you can use to query your database.
It's the same as `prisma` from `wasp/server`.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`prisma`](#prisma)

##### req {#req-1}

> **req**: `Request`

The [Express request object](https://expressjs.com/en/api.html#req) of
the request that triggered the hook, from which you can access the
request headers, cookies, etc.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`req`](#req)

##### user {#user}

> **user**: [`UserEntity`](#userentity)

The user who completed email verification.

***

### OnAfterLoginHookParams {#onafterloginhookparams}

The input of the [`onAfterLogin`](#onafterloginhook) hook.

#### Extends

- [`CommonAuthHookParams`](#commonauthhookparams)

#### Properties

##### oauth? {#oauth}

> `optional` **oauth?**: [`OAuthData`](#oauthdata)

The OAuth flow's data. Only present if the user logged in with
[social auth](https://wasp.sh/docs/features/auth/social-auth/overview).

##### prisma {#prisma-2}

> **prisma**: [`PrismaClient`](../server.md#prismaclient)

The Prisma client instance, which you can use to query your database.
It's the same as `prisma` from `wasp/server`.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`prisma`](#prisma)

##### providerId {#providerid}

> **providerId**: [`ProviderId`](#providerid-4)

The auth identity the user logged in with.

##### req {#req-2}

> **req**: `Request`

The [Express request object](https://expressjs.com/en/api.html#req) of
the request that triggered the hook, from which you can access the
request headers, cookies, etc.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`req`](#req)

##### user {#user-1}

> **user**: [`UserEntity`](#userentity)

The logged-in user.

***

### OnAfterSignupHookParams {#onaftersignuphookparams}

The input of the [`onAfterSignup`](#onaftersignuphook) hook.

#### Extends

- [`CommonAuthHookParams`](#commonauthhookparams)

#### Properties

##### oauth? {#oauth-1}

> `optional` **oauth?**: [`OAuthData`](#oauthdata)

The OAuth flow's data. Only present if the user signed up with
[social auth](https://wasp.sh/docs/features/auth/social-auth/overview).

##### prisma {#prisma-3}

> **prisma**: [`PrismaClient`](../server.md#prismaclient)

The Prisma client instance, which you can use to query your database.
It's the same as `prisma` from `wasp/server`.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`prisma`](#prisma)

##### providerId {#providerid-1}

> **providerId**: [`ProviderId`](#providerid-4)

The auth identity the user signed up with.

##### req {#req-3}

> **req**: `Request`

The [Express request object](https://expressjs.com/en/api.html#req) of
the request that triggered the hook, from which you can access the
request headers, cookies, etc.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`req`](#req)

##### user {#user-2}

> **user**: [`CreateUserResult`](#createuserresult)

The user that was created.

***

### OnBeforeLoginHookParams {#onbeforeloginhookparams}

The input of the [`onBeforeLogin`](#onbeforeloginhook) hook.

#### Extends

- [`CommonAuthHookParams`](#commonauthhookparams)

#### Properties

##### prisma {#prisma-4}

> **prisma**: [`PrismaClient`](../server.md#prismaclient)

The Prisma client instance, which you can use to query your database.
It's the same as `prisma` from `wasp/server`.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`prisma`](#prisma)

##### providerId {#providerid-2}

> **providerId**: [`ProviderId`](#providerid-4)

The auth identity the user is logging in with.

##### req {#req-4}

> **req**: `Request`

The [Express request object](https://expressjs.com/en/api.html#req) of
the request that triggered the hook, from which you can access the
request headers, cookies, etc.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`req`](#req)

##### user {#user-3}

> **user**: [`UserEntity`](#userentity)

The user that is trying to log in.

***

### OnBeforeOAuthRedirectHookParams {#onbeforeoauthredirecthookparams}

The input of the [`onBeforeOAuthRedirect`](#onbeforeoauthredirecthook)
hook.

#### Extends

- [`CommonAuthHookParams`](#commonauthhookparams)

#### Properties

##### oauth {#oauth-2}

> **oauth**: `object`

The OAuth flow's data.

###### uniqueRequestId

> **uniqueRequestId**: `string`

The unique request ID of the OAuth flow (you might know it as the
`state` parameter in OAuth). The `onAfterSignup` and `onAfterLogin` hooks
receive the same ID in [OAuthData](#oauthdata).

##### prisma {#prisma-5}

> **prisma**: [`PrismaClient`](../server.md#prismaclient)

The Prisma client instance, which you can use to query your database.
It's the same as `prisma` from `wasp/server`.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`prisma`](#prisma)

##### req {#req-5}

> **req**: `Request`

The [Express request object](https://expressjs.com/en/api.html#req) of
the request that triggered the hook, from which you can access the
request headers, cookies, etc.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`req`](#req)

##### url {#url}

> **url**: `URL`

The URL of the OAuth provider that Wasp will redirect the user to.

***

### OnBeforeSignupHookParams {#onbeforesignuphookparams}

The input of the [`onBeforeSignup`](#onbeforesignuphook) hook.

#### Extends

- [`CommonAuthHookParams`](#commonauthhookparams)

#### Properties

##### prisma {#prisma-6}

> **prisma**: [`PrismaClient`](../server.md#prismaclient)

The Prisma client instance, which you can use to query your database.
It's the same as `prisma` from `wasp/server`.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`prisma`](#prisma)

##### providerId {#providerid-3}

> **providerId**: [`ProviderId`](#providerid-4)

The auth identity the user is signing up with.

##### req {#req-6}

> **req**: `Request`

The [Express request object](https://expressjs.com/en/api.html#req) of
the request that triggered the hook, from which you can access the
request headers, cookies, etc.

###### Inherited from

[`CommonAuthHookParams`](#commonauthhookparams).[`req`](#req)

***

### SlackOAuthClient {#slackoauthclient}

Arctic's OAuth client for Slack.

#### Methods

##### createAuthorizationURL() {#createauthorizationurl-5}

> **createAuthorizationURL**(`state`, `options?`): `Promise`\<`URL`\>

###### Parameters

###### state

`string`

###### options?

[`AuthorizationURLOptions`](#authorizationurloptions)

###### Returns

`Promise`\<`URL`\>

##### validateAuthorizationCode() {#validateauthorizationcode-5}

> **validateAuthorizationCode**(`code`): `Promise`\<[`SlackTokens`](#slacktokens)\>

###### Parameters

###### code

`string`

###### Returns

`Promise`\<[`SlackTokens`](#slacktokens)\>

***

### SlackTokens {#slacktokens}

The OAuth tokens Slack returns.

#### Properties

##### accessToken {#accesstoken-6}

> **accessToken**: `string`

##### idToken {#idtoken-3}

> **idToken**: `string`

***

### UserEntity {#userentity}

Your app's user entity: the Prisma model you set as `auth.userEntity` in
your app spec (usually `User`).

Wasp generates the real type from your Prisma schema, so it has the fields
you defined on that model.

***

### EmailContent {#emailcontent}

> **EmailContent** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-html"></a> `html` | `string` |
| <a id="property-subject"></a> `subject` | `string` |
| <a id="property-text"></a> `text` | `string` |

***

### PossibleProviderData {#possibleproviderdata}

> **PossibleProviderData** = `object`

This type is used for type-level programming e.g. to enumerate
all possible provider data types.

The keys of this type are the names of the providers and the values
are the types of the provider data.

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-discord"></a> `discord` | [`OAuthProviderData`](#oauthproviderdata) |
| <a id="property-email"></a> `email` | [`EmailProviderData`](#emailproviderdata) |
| <a id="property-github"></a> `github` | [`OAuthProviderData`](#oauthproviderdata) |
| <a id="property-google"></a> `google` | [`OAuthProviderData`](#oauthproviderdata) |
| <a id="property-keycloak"></a> `keycloak` | [`OAuthProviderData`](#oauthproviderdata) |
| <a id="property-microsoft"></a> `microsoft` | [`OAuthProviderData`](#oauthproviderdata) |
| <a id="property-slack"></a> `slack` | [`OAuthProviderData`](#oauthproviderdata) |
| <a id="property-username"></a> `username` | [`UsernameProviderData`](#usernameproviderdata) |

***

### UserSignupFieldFn {#usersignupfieldfn}

> **UserSignupFieldFn** = (`data`) => `unknown`

A function that computes the value of an extra signup field. See
[defineUserSignupFields](#defineusersignupfields).

#### Parameters

##### data

\{\[`key`: `string`\]: `unknown`; \}

#### Returns

`unknown`

***

### UserSignupFields {#usersignupfields}

> **UserSignupFields** = \{\[`field`: `string`\]: [`UserSignupFieldFn`](#usersignupfieldfn); \}

The object [defineUserSignupFields](#defineusersignupfields) receives.

#### Index Signature

\[`field`: `string`\]: [`UserSignupFieldFn`](#usersignupfieldfn)
