# wasp/client/auth

Client-side auth APIs: getting the logged-in user, logging out, the
generated [Auth UI](https://wasp.sh/docs/features/auth/ui) components, and
the functions and helpers for building your own auth UI.

Only available if your app has
[auth](https://wasp.sh/docs/features/auth/overview) enabled. Some exports
depend on the auth methods your app enables:

- With [Email](https://wasp.sh/docs/features/auth/email/overview) auth:
  the email versions of [login](#login) and [signup](#signup), and
  [requestPasswordReset](#requestpasswordreset), [resetPassword](#resetpassword), [verifyEmail](#verifyemail),
  [ForgotPasswordForm](#forgotpasswordform), [ResetPasswordForm](#resetpasswordform), and
  [VerifyEmailForm](#verifyemailform).
- With
  [Username & password](https://wasp.sh/docs/features/auth/username-and-pass/overview)
  auth: the username versions of [login](#login) and [signup](#signup).
- With a [social auth](https://wasp.sh/docs/features/auth/social-auth/overview)
  provider: that provider's sign-in URL and button, e.g.
  [googleSignInUrl](#googlesigninurl) and [GoogleSignInButton](#googlesigninbutton) for Google.

[login](#login), [logout](#logout), [signup](#signup), [verifyEmail](#verifyemail),
[requestPasswordReset](#requestpasswordreset), and [resetPassword](#resetpassword) reject with a
[`HttpError`](../errors.md#httperror) if the server responds with an
error, instead of resolving with `success: false`.

## Type Aliases

### CustomizationOptions {#customizationoptions}

> **CustomizationOptions** = `object`

Props you can pass to all the Auth UI forms to customize their look:

- `appearance`: customizes the form's colors and font sizes. The Auth UI
  uses CSS variables in its styling, and you can override the default theme
  tokens by setting them in `appearance.colors` (e.g. `brand`,
  `brandAccent`, `submitButtonText`) and `appearance.fontSizes`.
- `logo`: the path to your logo, which the form shows at the top.
- `socialLayout`: the layout of the social login buttons, which can be
  `"horizontal"` (the default) or `"vertical"`.

#### Example

We recommend defining your appearance in a separate file and importing it
into your components:

```ts
// src/appearance.ts
import type { CustomizationOptions } from "wasp/client/auth";

export const authAppearance: CustomizationOptions["appearance"] = {
  colors: {
    brand: "#5969b8", // blue
    brandAccent: "#de5998", // pink
    submitButtonText: "white",
  },
};
```

```tsx
// src/LoginPage.tsx
import { LoginForm } from "wasp/client/auth";
import { authAppearance } from "./appearance";
import todoLogo from "./todoLogo.png";

export function LoginPage() {
  return (
    <LoginForm
      appearance={authAppearance}
      logo={todoLogo}
      socialLayout="vertical"
    />
  );
}
```

#### See

[Customizing the Auth UI](https://wasp.sh/docs/features/auth/ui)

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-appearance"></a> `appearance?` | `object` |
| `appearance.colors?` | `object` |
| `appearance.colors.brand?` | `string` |
| `appearance.colors.brandAccent?` | `string` |
| `appearance.colors.darkRed?` | `string` |
| `appearance.colors.errorBackground?` | `string` |
| `appearance.colors.errorText?` | `string` |
| `appearance.colors.formErrorText?` | `string` |
| `appearance.colors.gray400?` | `string` |
| `appearance.colors.gray500?` | `string` |
| `appearance.colors.gray600?` | `string` |
| `appearance.colors.gray700?` | `string` |
| `appearance.colors.green?` | `string` |
| `appearance.colors.red?` | `string` |
| `appearance.colors.submitButtonText?` | `string` |
| `appearance.colors.successBackground?` | `string` |
| `appearance.colors.successText?` | `string` |
| `appearance.colors.waspYellow?` | `string` |
| `appearance.fontSizes?` | `object` |
| `appearance.fontSizes.sm?` | `string` |
| <a id="property-logo"></a> `logo?` | `string` |
| <a id="property-sociallayout"></a> `socialLayout?` | `"horizontal"` \| `"vertical"` |

## Variables

### discordSignInUrl {#discordsigninurl}

> `const` **discordSignInUrl**: `string`

The URL that starts the [Discord](https://wasp.sh/docs/features/auth/social-auth/discord)
login flow. Use it as a link's `href` to build your own sign-in button.

Only available with Discord auth.

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### getMe {#getme}

> `const` **getMe**: [`Query`](#query)\<`void`, [`AuthUser`](../auth.md#authuser) \| `null`\>

The Query that [useAuth](#useauth) uses to fetch the logged-in user.

You can call it directly, or pass it to
[useQuery](operations.md#usequery).
It resolves to `null` if the user isn't logged in.

***

### githubSignInUrl {#githubsigninurl}

> `const` **githubSignInUrl**: `string`

The URL that starts the [GitHub](https://wasp.sh/docs/features/auth/social-auth/github)
login flow. Use it as a link's `href` to build your own sign-in button.

Only available with GitHub auth.

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### googleSignInUrl {#googlesigninurl}

> `const` **googleSignInUrl**: `string`

The URL that starts the [Google](https://wasp.sh/docs/features/auth/social-auth/google)
login flow. Use it as a link's `href` to build your own sign-in button.

Only available with Google auth.

#### Example

```tsx
import { googleSignInUrl } from "wasp/client/auth";

export const LoginPage = () => {
  return <a href={googleSignInUrl}>Sign in with Google</a>;
};
```

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### keycloakSignInUrl {#keycloaksigninurl}

> `const` **keycloakSignInUrl**: `string`

The URL that starts the [Keycloak](https://wasp.sh/docs/features/auth/social-auth/keycloak)
login flow. Use it as a link's `href` to build your own sign-in button.

Only available with Keycloak auth.

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### microsoftSignInUrl {#microsoftsigninurl}

> `const` **microsoftSignInUrl**: `string`

The URL that starts the [Microsoft](https://wasp.sh/docs/features/auth/social-auth/microsoft)
login flow. Use it as a link's `href` to build your own sign-in button.

Only available with Microsoft auth.

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### passwordValidationSchema {#passwordvalidationschema}

> `const` **passwordValidationSchema**: [`PasswordValidationSchema`](../auth.md#passwordvalidationschema)

The Zod schema that new passwords must pass: your app's
[password validation schema](https://wasp.sh/docs/features/auth/overview#custom-password-rules),
or Wasp's default rules when you didn't set one.

The Auth UI forms already check it. Use it to check passwords in your own
signup or password reset forms.

#### Example

```ts
import { passwordValidationSchema } from "wasp/client/auth";

const result = passwordValidationSchema.safeParse(password);
```

#### See

[Custom password rules](https://wasp.sh/docs/features/auth/overview#custom-password-rules)

***

### slackSignInUrl {#slacksigninurl}

> `const` **slackSignInUrl**: `string`

The URL that starts the [Slack](https://wasp.sh/docs/features/auth/social-auth/slack)
login flow. Use it as a link's `href` to build your own sign-in button.

Only available with Slack auth.

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

## Functions

### login() {#login}

#### Call Signature

> **login**(`data`): `Promise`\<`void`\>

Logs the user in with [Email](https://wasp.sh/docs/features/auth/email/overview)
auth.

Only available with Email auth. Make sure to redirect the user on success
(e.g. to the main page of the app).

##### Parameters

###### data

The user's credentials.

###### email

`string`

The user's email.

###### password

`string`

The user's password.

##### Returns

`Promise`\<`void`\>

##### Example

```ts
import { login } from "wasp/client/auth";

try {
  await login({ email: email.trim(), password });
  navigate("/");
} catch (error) {
  setError(error);
}
```

##### See

[Create your own UI for email auth](https://wasp.sh/docs/features/auth/email/create-your-own-ui)

#### Call Signature

> **login**(`data`): `Promise`\<`void`\>

Logs the user in with
[Username & password](https://wasp.sh/docs/features/auth/username-and-pass/overview)
auth.

Only available with Username & password auth. Make sure to redirect the
user on success (e.g. to the main page of the app).

##### Parameters

###### data

The user's credentials.

###### password

`string`

The user's password.

###### username

`string`

The user's username.

##### Returns

`Promise`\<`void`\>

##### Example

```ts
import { login } from "wasp/client/auth";

try {
  await login({ username, password });
  navigate("/");
} catch (error) {
  setError(error);
}
```

##### See

[Create your own UI for username and password auth](https://wasp.sh/docs/features/auth/username-and-pass/create-your-own-ui)

***

### logout() {#logout}

> **logout**(): `Promise`\<`void`\>

Logs the user out.

It deletes the session from the server and the user's data from the
client, and clears the cache of all Queries. It removes the local data even
if the request to the server fails, though the returned Promise still
rejects.

#### Returns

`Promise`\<`void`\>

#### Example

```tsx
import { logout } from "wasp/client/auth";

const LogoutButton = () => {
  return <button onClick={logout}>Logout</button>;
};
```

#### See

[Logout action](https://wasp.sh/docs/features/auth/overview#logout-action)

***

### requestPasswordReset() {#requestpasswordreset}

> **requestPasswordReset**(`data`): `Promise`\<\{ `success`: `boolean`; \}\>

Sends the user a password reset email. It doesn't reset their password.

Only available with [Email](https://wasp.sh/docs/features/auth/email/overview)
auth.

#### Parameters

##### data

The password reset request.

<div className="api-nested">

###### email

`string`

The email of the user whose password to reset.

</div>

#### Returns

`Promise`\<\{ `success`: `boolean`; \}\>

#### Example

```ts
import { requestPasswordReset } from "wasp/client/auth";

await requestPasswordReset({ email: email.trim() });
```

#### See

[Create your own UI for email auth](https://wasp.sh/docs/features/auth/email/create-your-own-ui)

***

### resetPassword() {#resetpassword}

> **resetPassword**(`data`): `Promise`\<\{ `success`: `boolean`; \}\>

Confirms a password reset and sets the user's new password.

Only available with [Email](https://wasp.sh/docs/features/auth/email/overview)
auth. Make sure to redirect the user on success (e.g. to the login page).

#### Parameters

##### data

The password reset data.

<div className="api-nested">

###### password

`string`

The user's new password.

###### token

`string`

The token Wasp created when the user requested the
password reset. Wasp puts it in the `token` query parameter of the link in
the password reset email.

</div>

#### Returns

`Promise`\<\{ `success`: `boolean`; \}\>

#### Example

```ts
import { resetPassword } from "wasp/client/auth";

const token = new URLSearchParams(location.search).get("token");
if (!token) throw new Error("Token not found in URL");
await resetPassword({ token, password });
navigate("/login");
```

#### See

[Create your own UI for email auth](https://wasp.sh/docs/features/auth/email/create-your-own-ui)

***

### signup() {#signup}

#### Call Signature

> **signup**(`data`): `Promise`\<\{ `success`: `boolean`; \}\>

Signs the user up with
[Email](https://wasp.sh/docs/features/auth/email/overview) auth, and sends
them the verification email.

Only available with Email auth. It doesn't log the user in, since they
still need to verify their email.

By default, Wasp only saves the `email` and `password` fields. If you
[define extra signup fields](https://wasp.sh/docs/features/auth/overview#customizing-the-signup-process),
pass them in `data` too.

##### Parameters

###### data

`object` & [`UserEmailSignupFields`](../auth/providers.md#useremailsignupfields)

The new user's data: `email` and `password` (both required), plus
your extra signup fields.

##### Returns

`Promise`\<\{ `success`: `boolean`; \}\>

##### Example

```ts
import { signup } from "wasp/client/auth";

try {
  await signup({ email: email.trim(), password });
  setNeedsConfirmation(true);
} catch (error) {
  setError(error);
}
```

##### See

[Create your own UI for email auth](https://wasp.sh/docs/features/auth/email/create-your-own-ui)

#### Call Signature

> **signup**(`data`): `Promise`\<`void`\>

Signs the user up with
[Username & password](https://wasp.sh/docs/features/auth/username-and-pass/overview)
auth.

Only available with Username & password auth. It doesn't log the user in:
call [login](#login) after it.

By default, Wasp only saves the `username` and `password` fields. If you
[define extra signup fields](https://wasp.sh/docs/features/auth/overview#customizing-the-signup-process),
pass them in `data` too.

##### Parameters

###### data

`object` & [`UserUsernameAndPasswordSignupFields`](../auth/providers.md#userusernameandpasswordsignupfields)

The new user's data: `username` and `password` (both required),
plus your extra signup fields.

##### Returns

`Promise`\<`void`\>

##### Example

```ts
import { login, signup } from "wasp/client/auth";

try {
  await signup({ username, password });
  await login({ username, password });
  navigate("/");
} catch (error) {
  setError(error);
}
```

##### See

[Create your own UI for username and password auth](https://wasp.sh/docs/features/auth/username-and-pass/create-your-own-ui)

***

### useAuth() {#useauth}

> **useAuth**(): `UseQueryResult`\<[`AuthUser`](../auth.md#authuser) \| `null`\>

Gets the logged-in user from a React component, and keeps it up to date.

It's a thin wrapper over the
[useQuery](operations.md#usequery)
hook (calling the [getMe](#getme) Query), and returns data in the same format.

You can use it in any page. In pages with `authRequired`, you can use the
`user` prop instead.

#### Returns

`UseQueryResult`\<[`AuthUser`](../auth.md#authuser) \| `null`\>

_react-query_'s result object, whose `data` is the logged-in
[AuthUser](../auth.md#authuser), `null` if the user isn't logged in, or `undefined` until
the Query first loads.

#### Example

```tsx
import { useAuth, logout } from "wasp/client/auth";
import { Link } from "react-router";
import Todo from "../Todo";

export function Main() {
  const { data: user } = useAuth();

  if (!user) {
    return (
      <span>
        Please <Link to="/login">login</Link> or{" "}
        <Link to="/signup">sign up</Link>.
      </span>
    );
  } else {
    return (
      <>
        <button onClick={logout}>Logout</button>
        <Todo />
      </>
    );
  }
}
```

#### See

[Getting the `user` in non-authenticated routes](https://wasp.sh/docs/features/auth/overview#getting-the-user-in-non-authenticated-routes)

***

### verifyEmail() {#verifyemail}

> **verifyEmail**(`data`): `Promise`\<\{ `reason?`: `string`; `success`: `boolean`; \}\>

Marks the user's email as verified and their account as active.

Only available with [Email](https://wasp.sh/docs/features/auth/email/overview)
auth. Make sure to redirect the user on success (e.g. to the login page).

#### Parameters

##### data

The verification data.

<div className="api-nested">

###### token

`string`

The token Wasp created when the user signed up. Wasp puts
it in the `token` query parameter of the link in the verification email.

</div>

#### Returns

`Promise`\<\{ `reason?`: `string`; `success`: `boolean`; \}\>

#### Example

```ts
import { verifyEmail } from "wasp/client/auth";

const token = new URLSearchParams(location.search).get("token");
if (!token) throw new Error("Token not found in URL");
await verifyEmail({ token });
navigate("/login");
```

#### See

[Create your own UI for email auth](https://wasp.sh/docs/features/auth/email/create-your-own-ui)

## Components

### \<FormError\> {#formerror}

> `const` **FormError**: `React.ForwardRefExoticComponent`\<`Omit`\<`React.DetailedHTMLProps`\<`React.HTMLAttributes`\<`HTMLDivElement`\>, `HTMLDivElement`\>, `"ref"`\> & `React.RefAttributes`\<`HTMLDivElement`\>\>

A form field error message, styled like the rest of the Auth UI. Use it to
build the extra fields you pass to [SignupForm](#signupform).

#### See

[Using a list of extra fields](https://wasp.sh/docs/features/auth/overview#using-a-list-of-extra-fields)

***

### \<FormInput\> {#forminput}

> `const` **FormInput**: `React.ForwardRefExoticComponent`\<`Omit`\<`React.DetailedHTMLProps`\<`React.InputHTMLAttributes`\<`HTMLInputElement`\>, `HTMLInputElement`\>, `"ref"`\> & `React.RefAttributes`\<`HTMLInputElement`\>\>

A text input, styled like the rest of the Auth UI. Use it to build the extra
fields you pass to [SignupForm](#signupform).

#### See

[Using a list of extra fields](https://wasp.sh/docs/features/auth/overview#using-a-list-of-extra-fields)

***

### \<FormItemGroup\> {#formitemgroup}

> `const` **FormItemGroup**: `React.ForwardRefExoticComponent`\<`Omit`\<`React.DetailedHTMLProps`\<`React.HTMLAttributes`\<`HTMLDivElement`\>, `HTMLDivElement`\>, `"ref"`\> & `React.RefAttributes`\<`HTMLDivElement`\>\>

A wrapper for a form field, which groups its label, input, and error.
Use it to build the extra fields you pass to [SignupForm](#signupform), so they
look like the rest of the form.

#### See

[Using a list of extra fields](https://wasp.sh/docs/features/auth/overview#using-a-list-of-extra-fields)

***

### \<FormLabel\> {#formlabel}

> `const` **FormLabel**: `React.ForwardRefExoticComponent`\<`Omit`\<`React.DetailedHTMLProps`\<`React.LabelHTMLAttributes`\<`HTMLLabelElement`\>, `HTMLLabelElement`\>, `"ref"`\> & `React.RefAttributes`\<`HTMLLabelElement`\>\>

A form field label, styled like the rest of the Auth UI. Use it to build
the extra fields you pass to [SignupForm](#signupform).

#### See

[Using a list of extra fields](https://wasp.sh/docs/features/auth/overview#using-a-list-of-extra-fields)

***

### \<FormPasswordInput\> {#formpasswordinput}

> `const` **FormPasswordInput**: `React.ForwardRefExoticComponent`\<`Omit`\<`Omit`\<`React.DetailedHTMLProps`\<`React.InputHTMLAttributes`\<`HTMLInputElement`\>, `HTMLInputElement`\>, `"ref"`\>, `"type"`\> & `React.RefAttributes`\<`HTMLInputElement`\>\>

A password input with a button that shows or hides the password, styled like
the rest of the Auth UI. It takes the same props as an `<input>`, except
`type`. Use it to build the extra fields you pass to [SignupForm](#signupform).

#### See

[Using a list of extra fields](https://wasp.sh/docs/features/auth/overview#using-a-list-of-extra-fields)

***

### \<FormTextarea\> {#formtextarea}

> `const` **FormTextarea**: `React.ForwardRefExoticComponent`\<`Omit`\<`React.DetailedHTMLProps`\<`React.TextareaHTMLAttributes`\<`HTMLTextAreaElement`\>, `HTMLTextAreaElement`\>, `"ref"`\> & `React.RefAttributes`\<`HTMLTextAreaElement`\>\>

A textarea, styled like the rest of the Auth UI. Use it to build the extra
fields you pass to [SignupForm](#signupform).

#### See

[Using a list of extra fields](https://wasp.sh/docs/features/auth/overview#using-a-list-of-extra-fields)

***

### \<DiscordSignInButton\> {#discordsigninbutton}

> **DiscordSignInButton**(): `Element`

A button that starts the [Discord](https://wasp.sh/docs/features/auth/social-auth/discord)
login flow, styled like the Auth UI's.

Only available with Discord auth.

#### Returns

`Element`

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### \<ForgotPasswordForm\> {#forgotpasswordform}

> **ForgotPasswordForm**(`props`): `Element`

A form where users who forgot their password can request a password reset
email.

Only available with [Email](https://wasp.sh/docs/features/auth/email/overview)
auth.

#### Parameters

##### props

[`CustomizationOptions`](#customizationoptions)

Options to customize the form's look.

#### Returns

`Element`

#### Example

```tsx
import { ForgotPasswordForm } from "wasp/client/auth";

export function ForgotPasswordPage() {
  return <ForgotPasswordForm />;
}
```

#### See

[Forgot password form](https://wasp.sh/docs/features/auth/ui#forgot-password-form)

***

### \<GitHubSignInButton\> {#githubsigninbutton}

> **GitHubSignInButton**(): `Element`

A button that starts the [GitHub](https://wasp.sh/docs/features/auth/social-auth/github)
login flow, styled like the Auth UI's.

Only available with GitHub auth.

#### Returns

`Element`

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### \<GoogleSignInButton\> {#googlesigninbutton}

> **GoogleSignInButton**(): `Element`

A button that starts the [Google](https://wasp.sh/docs/features/auth/social-auth/google)
login flow, styled like the Auth UI's.

Only available with Google auth.

#### Returns

`Element`

#### Example

```tsx
import { GoogleSignInButton } from "wasp/client/auth";

export const LoginPage = () => {
  return <GoogleSignInButton />;
};
```

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### \<KeycloakSignInButton\> {#keycloaksigninbutton}

> **KeycloakSignInButton**(): `Element`

A button that starts the [Keycloak](https://wasp.sh/docs/features/auth/social-auth/keycloak)
login flow, styled like the Auth UI's.

Only available with Keycloak auth.

#### Returns

`Element`

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### \<LoginForm\> {#loginform}

> **LoginForm**(`props`): `Element`

A login form, which shows the login fields and buttons of all the auth
methods your app enables.

#### Parameters

##### props

[`CustomizationOptions`](#customizationoptions)

Options to customize the form's look.

#### Returns

`Element`

#### Example

```tsx
import { LoginForm } from "wasp/client/auth";

export function LoginPage() {
  return <LoginForm />;
}
```

#### See

[Login form](https://wasp.sh/docs/features/auth/ui#login-form)

***

### \<MicrosoftSignInButton\> {#microsoftsigninbutton}

> **MicrosoftSignInButton**(): `Element`

A button that starts the [Microsoft](https://wasp.sh/docs/features/auth/social-auth/microsoft)
login flow, styled like the Auth UI's.

Only available with Microsoft auth.

#### Returns

`Element`

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### \<ResetPasswordForm\> {#resetpasswordform}

> **ResetPasswordForm**(`props`): `Element`

A form where users set a new password, after following the link in the
password reset email.

Only available with [Email](https://wasp.sh/docs/features/auth/email/overview)
auth. Render it in the page of the route you set as
`auth.methods.email.passwordReset.clientRoute`.

#### Parameters

##### props

[`CustomizationOptions`](#customizationoptions)

Options to customize the form's look.

#### Returns

`Element`

#### Example

```tsx
import { ResetPasswordForm } from "wasp/client/auth";

export function ResetPasswordPage() {
  return <ResetPasswordForm />;
}
```

#### See

[Reset password form](https://wasp.sh/docs/features/auth/ui#reset-password-form)

***

### \<SignupForm\> {#signupform}

> **SignupForm**(`props`): `Element`

A signup form, which shows the signup fields and buttons of all the auth
methods your app enables.

#### Parameters

##### props

[`CustomizationOptions`](#customizationoptions) & `object`

Options to customize the form's look, and:

- `additionalFields`: extra fields or UI to add to the form, e.g. for
  [extra signup fields](https://wasp.sh/docs/features/auth/overview#customizing-the-signup-process).
  It can be either a list of extra fields or a render function, and only has
  an effect with Email or Username & password auth.

  The list's items can be objects or render functions (you can combine
  them). Wasp adds them to the form one by one, in the order you pass them
  in:

  1. Objects are a simple way to describe new fields you need, but a bit
     less flexible than render functions. They have the following
     properties:

     - `name` (required): the name of the field.
     - `label` (required): the label of the field (used in the UI).
     - `type` (required): the type of the field, which can be `"input"` or
       `"textarea"`.
     - `validations`: an object with the validation rules for the field,
       which Wasp passes to `react-hook-form`'s `register` function (e.g.
       `{ required: "Address is required" }`). Read more about the available
       validation rules in the
       [react-hook-form docs](https://react-hook-form.com/docs/useform/register).

  2. Render functions can render any UI you want, but they require a bit
     more code. They receive two arguments and return a React node:

     - `form`: the `react-hook-form` object (read more about it in the
       [react-hook-form docs](https://react-hook-form.com/docs/useform)).
       Use its `form.register` function to register your fields.
     - `state`: the form state object, which has an `isLoading: boolean`
       property that tells whether the form is currently submitting.

  If you pass a single render function instead of a list, Wasp renders
  whatever it returns below the default fields.

#### Returns

`Element`

#### Examples

Adding a field with an object and another with a render function:

```tsx
import {
  SignupForm,
  FormError,
  FormInput,
  FormItemGroup,
  FormLabel,
} from "wasp/client/auth";

export const SignupPage = () => {
  return (
    <SignupForm
      additionalFields={[
        {
          name: "address",
          label: "Address",
          type: "input",
          validations: {
            required: "Address is required",
          },
        },
        (form, state) => {
          return (
            <FormItemGroup>
              <FormLabel>Phone Number</FormLabel>
              <FormInput
                {...form.register("phoneNumber", {
                  required: "Phone number is required",
                })}
                disabled={state.isLoading}
              />
              {form.formState.errors.phoneNumber && (
                <FormError>
                  {form.formState.errors.phoneNumber.message}
                </FormError>
              )}
            </FormItemGroup>
          );
        },
      ]}
    />
  );
};
```

Adding UI with a single render function:

```tsx
import { SignupForm, FormItemGroup } from "wasp/client/auth";

export const SignupPage = () => {
  return (
    <SignupForm
      additionalFields={(form, state) => {
        const username = form.watch("username");
        return (
          username && (
            <FormItemGroup>
              Hello there <strong>{username}</strong>
            </FormItemGroup>
          )
        );
      }}
    />
  );
};
```

#### See

 - [Signup form](https://wasp.sh/docs/features/auth/ui#signup-form)
 - [Customizing the signup component](https://wasp.sh/docs/features/auth/overview#2-customizing-the-signup-component)

***

### \<SlackSignInButton\> {#slacksigninbutton}

> **SlackSignInButton**(): `Element`

A button that starts the [Slack](https://wasp.sh/docs/features/auth/social-auth/slack)
login flow, styled like the Auth UI's.

Only available with Slack auth.

#### Returns

`Element`

#### See

[Create your own UI for social auth](https://wasp.sh/docs/features/auth/social-auth/create-your-own-ui)

***

### \<VerifyEmailForm\> {#verifyemailform}

> **VerifyEmailForm**(`props`): `Element`

A form that verifies the user's email, after they follow the link in the
verification email they receive when they sign up.

Only available with [Email](https://wasp.sh/docs/features/auth/email/overview)
auth. Render it in the page of the route you set as
`auth.methods.email.emailVerification.clientRoute`.

#### Parameters

##### props

[`CustomizationOptions`](#customizationoptions)

Options to customize the form's look.

#### Returns

`Element`

#### Example

```tsx
import { VerifyEmailForm } from "wasp/client/auth";

export function VerifyEmailPage() {
  return <VerifyEmailForm />;
}
```

#### See

[Verify email form](https://wasp.sh/docs/features/auth/ui#verify-email-form)

## Referenced Types

### AdditionalSignupField {#additionalsignupfield}

> **AdditionalSignupField** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-label"></a> `label` | `string` |
| <a id="property-name"></a> `name` | `string` |
| <a id="property-type"></a> `type` | `"input"` \| `"textarea"` |
| <a id="property-validations"></a> `validations?` | `RegisterOptions`\<[`LoginSignupFormFields`](#loginsignupformfields)\> |

***

### AdditionalSignupFieldRenderFn {#additionalsignupfieldrenderfn}

> **AdditionalSignupFieldRenderFn** = (`hookForm`, `formState`) => `React.ReactNode`

#### Parameters

##### hookForm

`UseFormReturn`\<[`LoginSignupFormFields`](#loginsignupformfields)\>

##### formState

[`FormState`](#formstate)

#### Returns

`React.ReactNode`

***

### AdditionalSignupFields {#additionalsignupfields}

> **AdditionalSignupFields** = ([`AdditionalSignupField`](#additionalsignupfield) \| [`AdditionalSignupFieldRenderFn`](#additionalsignupfieldrenderfn))[] \| [`AdditionalSignupFieldRenderFn`](#additionalsignupfieldrenderfn)

***

### ClientOperation {#clientoperation}

> **ClientOperation**\<`Input`, `Output`\> = [`IfAny`](#ifany)\<`Input`, (`args?`) => `Promise`\<`Output`\>, [`ClientOperationWithNonAnyInput`](#clientoperationwithnonanyinput)\<`Input`, `Output`\>\>

#### Type Parameters

##### Input {#input}

`Input`

##### Output {#output}

`Output`

***

### ClientOperationWithNonAnyInput {#clientoperationwithnonanyinput}

> **ClientOperationWithNonAnyInput**\<`Input`, `Output`\> = \[`Input`\] *extends* \[`never`\] ? (`args?`) => `Promise`\<`Output`\> : \[`Input`\] *extends* \[`void`\] ? () => `Promise`\<`Output`\> : (`args`) => `Promise`\<`Output`\>

#### Type Parameters

##### Input {#input-1}

`Input`

##### Output {#output-1}

`Output`

***

### FormState {#formstate}

> **FormState** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-isloading"></a> `isLoading` | `boolean` |

***

### IfAny {#ifany}

> **IfAny**\<`Value`, `Then`, `Else`\> = `0` *extends* `1` & `Value` ? `Then` : `Else`

#### Type Parameters

##### Value {#value}

`Value`

##### Then {#then}

`Then`

##### Else {#else}

`Else`

***

### LoginSignupFormFields {#loginsignupformfields}

> **LoginSignupFormFields** = \{\[`key`: `string`\]: `string`; \}

The raw values of the form's inputs, including the ones users add through
`additionalFields`.

#### Index Signature

\[`key`: `string`\]: `string`

***

### Query {#query}

> **Query**\<`Input`, `Output`\> = [`QueryFunction`](#queryfunction)\<`Input`, `Output`\> & [`QueryMetadata`](#querymetadata)

The client Query object type. It's a callable Query function with some extra
properties (metadata).

#### Type Parameters

##### Input {#input-2}

`Input`

##### Output {#output-2}

`Output`

***

### QueryFunction {#queryfunction}

> **QueryFunction**\<`Input`, `Output`\> = [`ClientOperation`](#clientoperation)\<`Input`, `Output`\>

The client Query function type.

#### Type Parameters

##### Input {#input-3}

`Input`

##### Output {#output-3}

`Output`

***

### QueryMetadata {#querymetadata}

> **QueryMetadata** = `object`

All extra properties (metadata) found on a Query object type.

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-querycachekey"></a> `queryCacheKey` | `string`[] |
| <a id="property-route"></a> `route` | [`Route`](../client.md#route) |
