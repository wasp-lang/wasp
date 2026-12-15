---
title: Responding to a security incident
sidebar_label: Responding to an incident
description: How to stop an attack on your Wasp app, revoke sessions, check for unauthorized logins, and find out what changed.
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Responding to a security incident

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.26" }} />

This guide walks you through what to do when your Wasp app might have been compromised: a vulnerability affected your app, whether in Wasp, a dependency, or your own code, or you've noticed activity you can't explain.

:::tip Coming from a Wasp security bulletin?
Follow the bulletin's instructions to patch your app first. It also tells you which accounts, routes, and tables to focus on in the steps below.
:::

Go through the steps in order. The first two matter most: **[stop the attack](#stop-the-attack) and [preserve evidence](#preserve-evidence) before you delete anything.** Once that's done, [find the affected accounts](#find-the-affected-accounts), [revoke their sessions](#revoke-sessions), and [remove any other access](#remove-what-the-attacker-left-behind) the attacker might still have.

Most steps need access to your production database. If you haven't done that before, follow [Connect to your production database](../deployment/database/connect-to-production.md).

## 1. Stop the attack {#stop-the-attack}

Close the hole before anything else: deploy the patch or workaround, and confirm it's live in production. If you're following a Wasp security bulletin, use its instructions. Everything below only helps once the vulnerability is closed. For example, if you revoke sessions while the vulnerable code is still running, the attacker can log right back in.

If you can't patch yet, consider turning off the affected feature, or taking the app offline, until you can.

Two things can't wait for the later steps. If any secrets might have leaked, [rotate them](#rotate-secrets) right away. And if personal data might have been exposed, [check your notification deadlines](#tell-your-users) now, since some start counting as soon as you become aware.

## 2. Preserve evidence {#preserve-evidence}

Cleaning up removes the records that tell you what happened. Before you delete or change anything:

- **Back up your database.** See [Change data safely](../deployment/database/connect-to-production.md#change-data-safely).
- **Export your logs.** Many hosting platforms keep logs only for a few days. Export your server logs, and any request or database logs your providers keep, before they expire. Like the backup, store them where only the people investigating can access them.
- **Start a timeline.** Write down when the vulnerable version was deployed, when you patched it, and each step you take from now on, all in the same time zone.

## 3. Find the affected accounts {#find-the-affected-accounts}

Work out every account the attacker could have used, not just the ones you've seen in the logs. A leaked password might only put one account at risk, while leaked database credentials put all of them at risk.

Then, for each affected account, think about what it can do in your app. The attacker could do anything the account can, so this tells you where to look later:

- **Can it manage users?** Look for new admins, invitations, role changes, and password resets. Any account the attacker could have taken over this way is affected too.
- **Can it read or change other users' data?** Look for exports, deletions, and changes of ownership. A single compromised admin can mean everyone's data was exposed.
- **Can it send emails, issue refunds, or spend money?** Check those services' records for activity the account's owner doesn't recognize.

The SQL in this guide works with Wasp auth's tables. If your app doesn't use Wasp auth, skip it, and check [your own tables](#your-own-tables) and [logs](#find-out-what-the-attacker-did) instead.

## 4. Revoke sessions {#revoke-sessions}

Patching your app doesn't end sessions the attacker already has. Wasp stores sessions in the database, so deleting a session logs it out immediately.

If you know which accounts were affected, **log out only those**, so your other users aren't bothered. If you can't narrow it down, log out everyone.

Before each `DELETE`, [preview the rows and use a transaction](../deployment/database/connect-to-production.md#change-data-safely).

<details>
<summary>If the attacker could write to your database, check for unusual sessions before deleting them</summary>

Sessions the attacker created by writing to the database directly might not look like the ones Wasp creates. This query lists sessions whose ID format or expiration date doesn't match Wasp 0.26's defaults:

```sql
SELECT a."userId", s."expiresAt"
FROM "Session" s
JOIN "Auth" a ON a."id" = s."userId"
WHERE s."expiresAt" > now() + interval '30 days'
   OR s."id" !~ '^[a-z2-7]{40}$';
```

Look into the accounts it returns. The attacker can make their sessions look normal, though, so an empty result doesn't mean nothing happened.

</details>

### Log out specific users

In Wasp's [auth tables](../../features/auth/entities.md#entities-explained), `Session.userId` holds the ID of the user's `Auth` row, not the user's own ID, so the query goes through `Auth` to match your users. Write the user IDs as numbers (`42`) or in single quotes (`'abc'`), depending on your `User` entity's ID type:

```sql
DELETE FROM "Session"
WHERE "userId" IN (
  SELECT "id" FROM "Auth" WHERE "userId" IN (<user-id-1>, <user-id-2>)
);
```

### Log out everyone

This ends every session in your app, so all your users will have to log in again:

```sql
DELETE FROM "Session";
```

## 5. Remove what the attacker left behind {#remove-what-the-attacker-left-behind}

Revoking sessions only ends logins that already happened. If the attacker added a way to log in, changed an account's login details, or created accounts of their own, they can still get back in. After you remove that access, [revoke the affected accounts' sessions](#revoke-sessions) again, in case the attacker used it in the meantime.

### Extra login identities

Each `AuthIdentity` row is a way to log in to an account: an email and password, a username and password, or a social login. If the attacker added one to an account, they can log in as that user whenever they want.

Wasp's built-in signup gives each user a single identity, so accounts with more than one are worth a closer look. For example, a user who signed up with Google but now also has a `username` identity:

```sql
SELECT a."userId", i."providerName", i."providerUserId"
FROM "AuthIdentity" i
JOIN "Auth" a ON a."id" = i."authId"
WHERE i."authId" IN (
  SELECT "authId" FROM "AuthIdentity" GROUP BY "authId" HAVING COUNT(*) > 1
)
ORDER BY a."userId";
```

Your own code might add identities too, so compare the results with your signup records or a backup from before the incident. Once you've confirmed an identity doesn't belong to the user, delete it:

```sql
DELETE FROM "AuthIdentity"
WHERE "providerName" = '<provider-name>' AND "providerUserId" = '<provider-user-id>';
```

### Changed login details

An account with a single identity can still be compromised, if the attacker changed it. For email logins, compare the identity's `providerUserId` (the email address) with a record of the user's address from before the incident, and restore it if it changed. If the password might have changed too, make sure the owner controls the address before you send them a password reset link.

### Accounts the attacker created

Look at the accounts created while your app was vulnerable, starting with admins. If your `User` entity has a `createdAt` field, use it to narrow the search.

If the attacker created accounts by writing to the database directly, those accounts skipped your normal signup:

- **Your [auth hooks](../../features/auth/hooks.md) didn't run for them.** Anything your hooks always create on signup, like a customer in your payment provider or an onboarding row, will be missing. A missing record doesn't prove an account is malicious, but it's a good reason to look closer.
- **They skipped email verification, but might look verified.** The attacker could set the account's verified flag themselves. Check your email provider's logs for a verification email instead.

Block access to the accounts you confirm the attacker created. Before you delete one, check what else it owns: deleting a user also deletes its `Auth`, `AuthIdentity`, and `Session` rows, but your own relations decide what happens to the rest of its records.

### Your own tables {#your-own-tables}

Check that the affected accounts still have only the access you gave them, and undo anything the attacker changed:

- Revert unauthorized role changes, and revoke API keys or access tokens the attacker created.
- Remove webhooks they added, and restore changed contact or payout details.
- Compare missing or reassigned records with a backup from before the incident. Restore the affected records without overwriting legitimate changes made since.

## 6. Find out what the attacker did {#find-out-what-the-attacker-did}

### Server logs

Wasp's server logs one line per request, with its method, URL, status code, and response time. It doesn't log which user made the request:

```
POST /auth/email/login 200 51.245 ms - 52
```

Search for requests to the routes named in the bulletin, or to your app's sensitive routes. Look for requests that succeeded (`2xx`) when they shouldn't have, bursts of requests, and activity at unusual times. If your hosting platform also records timestamps, IP addresses, or user agents, use them to group requests that came from the same client.

### Requests and database changes

Compare when requests came in with when records changed in your database, using `createdAt` and `updatedAt` fields where your entities have them. For example, a new user should come with a signup request (`/auth/email/signup`, `/auth/username/signup`) or a social login callback. If it appeared right after a request that shouldn't create users, that's a strong sign of abuse.

If a change has no matching request at all, rule out gaps in your logs, background jobs, and imports before blaming an attacker. And don't rely only on logs from your [auth hooks](../../features/auth/hooks.md): they won't show anything that bypassed them.

### Database query logs

Wasp doesn't log database queries by default, but your database provider might. If you have query logs, look for writes to the `Auth`, `AuthIdentity`, or `Session` tables outside of login and signup, and for queries missing a filter your code always adds, like a user ID.

### Third-party services

The affected accounts might have done things outside your database too. Check your providers' records for the same time window: refunds and subscription changes, emails sent from your domain, file downloads, or spikes in API usage.

## 7. Rotate secrets {#rotate-secrets}

If the attacker could read your server's environment variables, files, or configuration, assume they have every secret in there, and replace them. That includes `DATABASE_URL`, social login secrets like `GOOGLE_CLIENT_SECRET`, and API keys for the services your app uses.

For each one, create a new credential with the provider, update your [server's environment variables](../../advanced/env-vars.md), redeploy, and make sure the old credential no longer works.

If `JWT_SECRET` was exposed, generate a new one and redeploy. Wasp uses it to sign email verification links, password reset links, and social login codes, so the links you sent before the change stop working, and users have to request new ones. **Changing `JWT_SECRET` doesn't log anyone out**: sessions are stored in the database, so [revoke them](#revoke-sessions) separately.

## 8. Tell your users {#tell-your-users}

If personal data might have been exposed, find out who you have to notify, and by when. Depending on where you and your users are, there may be legal deadlines. For example, the [EU's data breach guidance](https://www.edpb.europa.eu/sme-data-protection-guide/data-breaches_en) explains when you have to notify a data protection authority within 72 hours.

Tell the affected users what happened, which of their data was involved, what you've done about it, and what they should do now, like resetting their password. Contact them at an address you know they control, not one the attacker might have changed.

## 9. Prevent it from happening again {#prevent-it-from-happening-again}

- **Fix the root cause everywhere.** Once you know what went wrong, look for the same pattern elsewhere in your app, and add a regression test.
- **Keep Wasp up to date.** Run [`wasp news`](../../advanced/cli.md) regularly to hear about security updates.
- **Keep what you'd need next time.** Automate your database backups, keep logs long enough to investigate an incident, and record who did what for sensitive actions like role changes and exports.

If you found a vulnerability in Wasp itself, report it as described in our [security policy](https://github.com/wasp-lang/wasp/blob/main/SECURITY.md).
