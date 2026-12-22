---
title: Custom sign-up actions for Wasp auth
sidebar_label: Custom sign-up actions
description: Write your own sign-up action in Wasp to add validation or store more data, with email and username examples. Wasp advises auth hooks or custom UI first.
---

import { CardLink } from '@site/src/components/CardLink'

# Custom sign-up actions

If you need to deeply hook into the sign-up process, you can create your own sign-up action and customize the code to, for example, add extra validation, store more data, or otherwise call custom code at registration time.

:::danger

Custom sign-up actions are complex, and we don't recommend creating a custom sign-up action unless you have a good reason to do so.
They also require you to be careful, as any small mistake will compromise the security of your app.

Before using custom actions, check if our support for [custom auth UI](../overview.md#custom-auth-ui) and for [auth hooks](../hooks.md) could fit well with your requirements.

:::

You are not able to use Wasp UI with custom sign-up actions, so you're expected to implement your own UI and call the custom actions you create from it.

## Example code

Below you will find a starting point for creating your own actions. The given implementation is similar to what Wasp does under the hood, and it is up to you to customize it.

### Email

```ts title="main.wasp.ts"
import { action, app } from "@wasp/spec"
import { onBeforeSignup } from "./src/auth/hooks" with { type: "ref" }
import { customSignup } from "./src/auth/signup" with { type: "ref" }

export default app({
  name: "myApp",
  wasp: { version: "{latestWaspVersion}" },
  title: "My App",
  head: ["<link rel='icon' href='/favicon.ico' />"],
  auth: {
    // ...
    onBeforeSignup,
  },
  spec: [
    action(customSignup),
  ],
})
```

```ts title="src/auth/hooks.ts" auto-js
import { HttpError } from "wasp/errors"

// This disables Wasp's default sign-up action
export const onBeforeSignup = async () => {
  throw new HttpError(403, "This sign-up method is disabled")
}
```

```ts title="src/auth/signup.ts" auto-js
import type { CustomSignup } from "wasp/server/operations";
import { HttpError } from "wasp/errors";
import {
  createEmailVerificationLink,
  createProviderId,
  createUser,
  ensurePasswordIsPresent,
  ensureValidEmail,
  ensureValidPassword,
  findAuthIdentity,
  getProviderData,
  sanitizeAndSerializeProviderData,
  sendEmailVerificationEmail,
} from "wasp/server/auth";

type CustomSignupInput = {
  email: string;
  password: string;
};

type CustomSignupOutput = {
  success: boolean;
  message: string;
};

export const customSignup: CustomSignup<
  CustomSignupInput,
  CustomSignupOutput
> = async (args, _context) => {
  ensureValidEmail(args);
  ensurePasswordIsPresent(args);
  ensureValidPassword(args);

  try {
    const providerId = createProviderId("email", args.email);
    const existingAuthIdentity = await findAuthIdentity(providerId);

    let providerData;

    if (existingAuthIdentity) {
      // User already exists, handle accordingly

      // For example, throw an error or return a message
      throw new HttpError(400, "Email already exists.");

      // Or, another example, you can check if the user is already
      // verified and re-send the verification email if not
      providerData = getProviderData<"email">(
        existingAuthIdentity.providerData,
      );
      if (providerData.isEmailVerified)
        throw new HttpError(400, "Email already verified.");
    }

    if (!providerData) {
      providerData = await sanitizeAndSerializeProviderData<"email">({
        // The provider will hash the password for us, so we don't need to do it here.
        hashedPassword: args.password,
        isEmailVerified: false,
        emailVerificationSentAt: null,
        passwordResetSentAt: null,
      });
      await createUser(
        providerId,
        providerData,
        // Any additional data you want to store on the User entity
        {},
      );
    }

    // `createProviderId` normalizes the email. Send the link to the normalized
    // address, because that's the one the link verifies.
    const email = providerId.providerUserId;

    // Verification link links to a client route e.g. /email-verification
    const verificationLink = await createEmailVerificationLink(
      email,
      "/email-verification",
    );
    try {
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
    } catch (e: unknown) {
      console.error("Failed to send email verification email:", e);
      throw new HttpError(500, "Failed to send email verification email.");
    }
  } catch (e: any) {
    return {
      success: false,
      message: e.message,
    };
  }

  // Your custom code after sign-up.
  // ...

  return {
    success: true,
    message: "User created successfully",
  };
};
```

### Username and password

```ts title="main.wasp.ts"
import { action, app } from "@wasp/spec"
import { onBeforeSignup } from "./src/auth/hooks" with { type: "ref" }
import { customSignup } from "./src/auth/signup" with { type: "ref" }

export default app({
  name: "myApp",
  wasp: { version: "{latestWaspVersion}" },
  title: "My App",
  auth: {
    // ...
    onBeforeSignup,
  },
  spec: [
    action(customSignup),
  ],
})
```

```ts title="src/auth/hooks.ts" auto-js
import { HttpError } from "wasp/errors"

// This disables Wasp's default sign-up action
export const onBeforeSignup = async () => {
  throw new HttpError(403, "This sign-up method is disabled")
}
```

```ts title="src/auth/signup.ts" auto-js
import type { CustomSignup } from "wasp/server/operations";
import {
  createProviderId,
  createUser,
  ensurePasswordIsPresent,
  ensureValidPassword,
  ensureValidUsername,
  sanitizeAndSerializeProviderData,
} from "wasp/server/auth";

type CustomSignupInput = {
  username: string;
  password: string;
};

type CustomSignupOutput = {
  success: boolean;
  message: string;
};

export const customSignup: CustomSignup<
  CustomSignupInput,
  CustomSignupOutput
> = async (args, _context) => {
  ensureValidUsername(args);
  ensurePasswordIsPresent(args);
  ensureValidPassword(args);

  try {
    const providerId = createProviderId("username", args.username);
    const providerData = await sanitizeAndSerializeProviderData<"username">({
      // The provider will hash the password for us, so we don't need to do it here.
      hashedPassword: args.password,
    });

    await createUser(providerId, providerData, {});
  } catch (e: any) {
    console.error("Error creating user:", e);
    return {
      success: false,
      message: e.message,
    };
  }

  return {
    success: true,
    message: "User created successfully",
  };
};
```

## Validators API Reference

We suggest using the built-in field validators for your authentication flow. You can import them from `wasp/server/auth`. These are the same validators that Wasp uses internally for the default authentication flow.

#### Username

<CardLink
  to="../../../api/wasp/server/auth#ensurevalidusername"
  kind="api"
  title="ensureValidUsername"
  description="Check that the username is present."
/>

#### Email

<CardLink
  to="../../../api/wasp/server/auth#ensurevalidemail"
  kind="api"
  title="ensureValidEmail"
  description="Check that the email is present and valid."
/>

#### Password

<CardLink
  to="../../../api/wasp/server/auth#ensurepasswordispresent"
  kind="api"
  title="ensurePasswordIsPresent"
  description="Check that the password is present."
/>

<CardLink
  to="../../../api/wasp/server/auth#ensurevalidpassword"
  kind="api"
  title="ensureValidPassword"
  description="Check that the password is valid."
/>
