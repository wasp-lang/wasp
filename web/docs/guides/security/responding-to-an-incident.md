---
title: "Responding to a security incident: contain, investigate, and clean up your Wasp app"
sidebar_label: Responding to an Incident
description: What to do when your Wasp app might be compromised. Patch, preserve evidence, revoke sessions for affected accounts, find logins an attacker left behind, check logs, and rotate secrets.
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Responding to a security incident

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.26" }} />

This guide walks you through what to do when your Wasp app might have been compromised: a vulnerability affected your app, whether in Wasp, a dependency, or your own code, or you've noticed activity you can't explain.

:::tip Coming from a Wasp security bulletin?
Follow the bulletin's steps to patch your app first. The bulletin also tells you which accounts, routes, and tables to focus on in the steps below.
:::

Go through the steps in order:

1. [Stop the attack](#stop-the-attack)
2. [Preserve evidence](#preserve-evidence)
3. [Find the affected accounts](#find-the-affected-accounts)
4. [Revoke sessions](#revoke-sessions)
5. [Remove what the attacker left behind](#remove-what-the-attacker-left-behind)
6. [Find out what the attacker did](#find-out-what-the-attacker-did)
7. [Rotate secrets](#rotate-secrets)
8. [Tell your users](#tell-your-users)
9. [Prevent it from happening again](#prevent-it-from-happening-again)

Most steps need a SQL shell on your production database. If you don't know how to open one, follow [Connect to your production database](../deployment/database/connect-to-production.md) first, and read its advice on [changing data safely](../deployment/database/connect-to-production.md#change-data-safely).

## How Wasp stores logins

When you use [Wasp auth](../../features/auth/overview.md), Wasp adds three tables next to your `User` table. You'll query them in the steps below:

- **`Auth`** links a user to their logins. Each user has one `Auth` row, and its `userId` column is the user's ID.
- **`AuthIdentity`** holds the ways to log in to an account: an email and password, a username and password, or a social login. `providerName` is the login method (`email`, `username`, `google`, ...) and `providerUserId` is the email, username, or the social provider's user ID. Its `authId` column points to the `Auth` row.
- **`Session`** holds the sessions of logged-in users. A session lasts 30 days, and using it extends it. Despite its name, its `userId` column is the **`Auth` row's ID**, not the user's ID.

So to go from a user ID to its logins and sessions, go through the `Auth` table:

```sql
SELECT "id" AS "authId" FROM "Auth" WHERE "userId" = <user-id>;
```

Write user IDs as numbers if your `User` entity's ID is an `Int`, or in single quotes (`'<user-id>'`) if it's a `String`.

Read more about these tables in [Auth entities](../../features/auth/entities.md#entities-explained).

## 1. Stop the attack {#stop-the-attack}

Close the hole before anything else: update to a patched version or apply the workaround, deploy, and confirm the new version is live in production. The steps below only help once the vulnerability is closed. For example, if you revoke sessions while the vulnerable code is still running, the attacker can log right back in.

If you can't patch yet and you think the vulnerability is being exploited, consider turning off the affected feature, or taking the app offline, until you can.

## 2. Preserve evidence {#preserve-evidence}

Cleaning up removes the records that tell you what happened. Before you delete or change anything:

- **Back up your database.** Take a snapshot with your provider, or use `pg_dump` (see [Change data safely](../deployment/database/connect-to-production.md#change-data-safely)).
- **Export your logs.** Many hosting platforms keep logs only for a few days, or only the latest lines. Export your server logs, and your platform's request logs if it has them, before they expire.
- **Start a timeline.** Write down when the vulnerable version was first deployed, when you patched it, and each thing you do from now on, with times.

## 3. Find the affected accounts {#find-the-affected-accounts}

Work out which accounts the attacker might have used. Depending on the vulnerability, that might be:

- **Specific accounts.** For example, an account whose password leaked, or a vulnerability that only exposes some accounts. Focus on these accounts in the rest of this guide.
- **Any account.** For example, a vulnerability in your login flow, or leaked database credentials. Treat every account as possibly affected, and use the [logs and the database](#find-out-what-the-attacker-did) to narrow it down.

Then, for each affected account, **list what it can do in your app**. The attacker could do anything the account can do, so this list tells you where to look later. Ask yourself:

- Is it an admin, or does it have other roles or permissions?
- Can it read or change other users' data?
- Can it create users, invite people, or change roles?
- Can it send emails or messages, issue refunds, or spend money (for example, on AI or third-party APIs)?
- Can it create API keys, webhooks, or other credentials?

An admin account with access to everyone's data means every user might be affected.

## 4. Revoke sessions {#revoke-sessions}

Wasp stores sessions in the database, so deleting a session logs that device out immediately.

Before you delete them, look at the sessions for evidence. If the attacker could write to your database, for example through a bug in your code or leaked database credentials, the sessions they created might not look like the ones Wasp creates. Wasp generates session IDs of 40 lowercase letters and digits, and sets them to expire at most 30 days from their last use. Sessions that don't fit were almost certainly not created by Wasp:

```sql
SELECT a."userId", s."expiresAt"
FROM "Session" s
JOIN "Auth" a ON a."id" = s."userId"
WHERE s."expiresAt" > now() + interval '30 days'
   OR s."id" !~ '^[a-z2-7]{40}$';
```

An attacker can make their sessions look normal, so an empty result doesn't mean nothing happened.

If you know which accounts were affected, **log out only those accounts**. This doesn't bother your other users:

```sql
DELETE FROM "Session"
WHERE "userId" IN (
  SELECT "id" FROM "Auth" WHERE "userId" IN (<user-id-1>, <user-id-2>)
);
```

If any account might be affected and you can't narrow it down, **log out everyone**:

```sql
DELETE FROM "Session";
```

Every user has to log in again, but nothing else is lost.

:::caution Logging out isn't enough
Revoking sessions only ends logins that already happened. If the attacker added a way to log in, changed an account's credentials, or created their own accounts, they can still get in. Check for those in the next step.
:::

## 5. Remove what the attacker left behind {#remove-what-the-attacker-left-behind}

### Extra login identities

Each row in `AuthIdentity` is a way to log in. If the attacker added one to an account, such as a username and password they chose, they can log in as that user whenever they want, even after you revoke its sessions.

Wasp's built-in signup gives each user [a single login identity](../../features/auth/entities.md#entities-explained), so unless your own code adds more, **any account with more than one identity is suspicious**. List them:

```sql
SELECT a."userId", i."providerName", i."providerUserId"
FROM "AuthIdentity" i
JOIN "Auth" a ON a."id" = i."authId"
WHERE i."authId" IN (
  SELECT "authId" FROM "AuthIdentity" GROUP BY "authId" HAVING COUNT(*) > 1
)
ORDER BY a."userId";
```

For each account, the identity the user signed up with is legitimate, and the others most likely belong to the attacker. For example, a `username` identity on an account that signed up with Google. Delete the attacker's identity, and then [revoke that account's sessions](#revoke-sessions) again, since the attacker might have used it to log in:

```sql
DELETE FROM "AuthIdentity"
WHERE "providerName" = '<provider-name>' AND "providerUserId" = '<provider-user-id>';
```

Also look at the affected accounts' own identities. If the attacker could change them, an email identity might now have the attacker's email address, which lets them reset the password. If you also store the user's email in your `User` table, compare the two.

### Accounts the attacker created

If the attacker could create users by writing to your database, those accounts didn't go through your signup, which has some consequences:

- **None of your [auth hooks](../../features/auth/hooks.md) ran for them.** Whatever your hooks always do on signup is missing for these accounts: a welcome email that was never sent, a customer record in your payment provider, default settings, an onboarding row. Accounts missing what your hooks always create almost certainly didn't sign up normally.
- **They skipped email verification, but might look verified.** The attacker chose every field, so the account might be marked as verified even though no email was ever sent. Don't trust that flag for these accounts.
- **They might have privileges you never gave them.** The attacker could set any field on the user, such as an `isAdmin` flag or a role. Look for these accounts first.

To find them, look at users created while your app was vulnerable, if your `User` entity has a `createdAt` field, and compare them with your real signups: signup emails your email provider sent, new customers in your payment provider, or signup events in your analytics.

Deleting a user also deletes its `Auth`, `AuthIdentity`, and `Session` rows. Check first what else the user owns in your own tables: depending on your relations, deleting it either deletes those records too or fails.

### Privileges and credentials in your own tables

Check that the affected accounts still have only the access you gave them. Look for:

- Changed roles, permissions, or admin flags.
- API keys, access tokens, or webhooks the attacker could have created.
- Changed contact details, payout details, or notification settings that send data or money somewhere else.

## 6. Find out what the attacker did {#find-out-what-the-attacker-did}

### Server logs

Wasp's server logs one line per request, with its method, path, status code, and response time:

```
POST /auth/email/login 200 51.245 ms - 52
```

Wasp doesn't log which user made each request, but your hosting platform adds a timestamp to each line, and many platforms also keep request logs with the client's IP address and user agent. Search them for requests to the routes named in the bulletin, or to your app's sensitive routes, and look for:

- Requests that succeeded (`2xx`) when they should have failed.
- Bursts of requests, or requests at unusual times.
- IP addresses or user agents that don't match your users.

### Requests and database changes

Compare when things were requested with when things changed in your database. Use `createdAt` and `updatedAt` fields if your entities have them. A change with no matching request is a strong sign of abuse. For example:

- A new user that appeared without a request to a signup route (`/auth/email/signup`, `/auth/username/signup`, or a social login callback), right after a request to a route that shouldn't create users.
- Records changed by an affected account at times its real owner says they weren't using the app.

### Database query logs

Wasp doesn't log database queries by default, but your database provider might, especially for slow queries. The [`pg_stat_statements`](https://www.postgresql.org/docs/current/pgstatstatements.html) extension, which many providers enable, also keeps statistics for each kind of query your database ran. Look for queries your app doesn't normally make, such as writes to the `Auth`, `AuthIdentity`, or `Session` tables from outside login and signup, or queries missing a filter your code always adds.

### Third-party services

The affected accounts might reach beyond your database. Depending on what they could do, check your payment provider (refunds, subscription changes), your email provider (emails sent from your domain), your AI or API providers (usage spikes), and your file storage (downloads).

## 7. Rotate secrets {#rotate-secrets}

Rotate your secrets if the attacker might have read them. For example, if they could run code on your server, read your environment variables or files, or used an account that can see your app's configuration.

For each secret, create a new one at its provider, update your server's environment variables, redeploy, and then revoke the old one:

- **`JWT_SECRET`**. Wasp uses it to sign email verification links, password reset links, and social login codes. Changing it makes all links sent before the change stop working, so users have to request new ones. It doesn't log anyone out: sessions are stored in the database, so [revoke them](#revoke-sessions) separately.
- **Database credentials** in `DATABASE_URL`.
- **Social login secrets**, like `GOOGLE_CLIENT_SECRET`.
- **Other API keys**: your email provider, payment provider, AI provider, file storage, and so on.

See [Env variables](../../advanced/env-vars.md) for the full list of variables Wasp uses.

## 8. Tell your users {#tell-your-users}

If accounts were accessed or personal data was exposed, tell the affected users what happened, which of their data was involved, what you've done about it, and what they should do, such as resetting their password or watching out for phishing emails.

Depending on where you and your users are, and what data was involved, you might also be legally required to notify a regulator or your users within a deadline. For example, the EU's GDPR requires notifying your data protection authority within 72 hours of becoming aware of a breach. Check what applies to you.

## 9. Prevent it from happening again {#prevent-it-from-happening-again}

- **Keep Wasp up to date.** Run [`wasp news`](../../advanced/cli.md) regularly, or follow our [Discord](https://discord.gg/rzdnErX) announcements, to hear about security updates.
- **Check your own code for the same kind of bug.** Once you know what went wrong, look for the same pattern elsewhere in your app. Common ones are trusting client input without validating it (for example, passing it straight into Prisma's `data`), and not checking who owns a record before reading or changing it.
- **Keep the evidence you'd need next time.** Send your logs to a service that keeps them longer, turn on automatic database backups, and record sensitive actions (like role changes or data exports) in your own audit table.

If you found a vulnerability in Wasp itself, report it as described in our [security policy](https://github.com/wasp-lang/wasp/blob/main/SECURITY.md).
