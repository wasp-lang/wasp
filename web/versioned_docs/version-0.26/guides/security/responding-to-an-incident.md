---
title: Responding to a security incident
sidebar_label: Responding to an incident
description: How to stop an attack on your Wasp app, revoke sessions, check for unauthorized logins, and find out what changed.
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Responding to a security incident

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.26" }} />

If you suspect someone broke into your Wasp app, **[stop the attack](#stop-the-attack) and [save the evidence](#preserve-evidence) before you delete anything**.

Then [find the affected accounts](#find-the-affected-accounts), [revoke their sessions](#revoke-sessions), and [remove any other access](#remove-what-the-attacker-left-behind).

## 1. Stop the attack {#stop-the-attack}

Deploy the patch or workaround and confirm it's live in production. If you're following a Wasp security bulletin, use its instructions. If you can't stop the attack yet, disable the affected feature or take the app offline.

[Rotate exposed secrets](#rotate-secrets) right away. [Check notification deadlines](#tell-your-users) as soon as you suspect personal data was exposed.

## 2. Preserve evidence {#preserve-evidence}

- [Back up your database](../deployment/database/connect-to-production.md#change-data-safely) before changing any rows.
- Export server logs and any request or database logs you have. Save them before they expire. Restrict access to the backup and logs.
- Record when you deployed the vulnerable version, when you patched it, and when you took each cleanup step. Use the same time zone throughout.

## 3. Find the affected accounts {#find-the-affected-accounts}

Include every account the attacker could have used, not just the ones you saw in the logs. For example, a leaked password might put one account at risk, while leaked database credentials could put all accounts at risk.

Use each account's permissions to decide what to check:

- Could it manage users? Check for new admins, invitations, role changes, and password resets. Include any accounts the attacker could take over this way.
- Could it read or change other users' data? Check for exports, deletions, and changes of ownership. Even one compromised admin account can expose everyone's data.
- Could it send email, issue refunds, or spend money? Check those services' records for activity the owner doesn't recognize.

If your app doesn't use Wasp auth, skip the Wasp SQL examples. Check [your own tables](#your-own-tables) and [logs](#find-out-what-the-attacker-did) for changes to your data.

## 4. Revoke sessions {#revoke-sessions}

Patching doesn't end existing sessions. If the bulletin calls for a full logout or you can't narrow down which accounts were at risk, log out everyone. Otherwise, **log out only the affected users**.

[Connect to your production database](../deployment/database/connect-to-production.md). Before each `DELETE`, [preview the rows and use a transaction](../deployment/database/connect-to-production.md#change-data-safely).

<details>
<summary>If the attacker could write to the database, check for unusual sessions before deleting them</summary>

This PostgreSQL query flags sessions whose expiration date or ID format doesn't match Wasp 0.26's defaults:

```sql
SELECT a."userId", s."expiresAt"
FROM "Session" s
JOIN "Auth" a ON a."id" = s."userId"
WHERE s."expiresAt" > now() + interval '30 days'
   OR s."id" !~ '^[a-z2-7]{40}$';
```

Investigate the accounts it returns. An empty result doesn't rule out a compromise.

</details>

### Log out specific users

In Wasp's [auth tables](../../features/auth/entities.md#entities-explained), `Session.userId` points to `Auth.id`. Use `Auth.userId` to match your app's user IDs. Replace the placeholders with numbers (e.g. `42`) or single-quoted strings (e.g. `'abc'`), depending on your ID type.

```sql
DELETE FROM "Session"
WHERE "userId" IN (
  SELECT "id" FROM "Auth" WHERE "userId" IN (<user-id-1>, <user-id-2>)
);
```

### Log out everyone

This ends all Wasp sessions. Every user will need to log in again.

```sql
DELETE FROM "Session";
```

## 5. Remove what the attacker left behind {#remove-what-the-attacker-left-behind}

An attacker who added a login or changed a password can sign back in. After you remove that access, [revoke the affected accounts' sessions](#revoke-sessions) again to end any new logins.

### Extra login identities

Wasp's built-in signup creates one `AuthIdentity` per user. Each identity is a way to sign in. Check accounts with more than one, such as a user who signed up with Google but now has a `username` identity too:

```sql
SELECT a."userId", i."providerName", i."providerUserId"
FROM "AuthIdentity" i
JOIN "Auth" a ON a."id" = i."authId"
WHERE i."authId" IN (
  SELECT "authId" FROM "AuthIdentity" GROUP BY "authId" HAVING COUNT(*) > 1
)
ORDER BY a."userId";
```

Compare the results with signup records or a backup from before the incident. Your own code may have added identities. Delete only identities you've confirmed don't belong to the user:

```sql
DELETE FROM "AuthIdentity"
WHERE "providerName" = '<provider-name>' AND "providerUserId" = '<provider-user-id>';
```

### Changed login details

Even an account with one identity can be compromised. For email logins, compare `AuthIdentity.providerUserId` with a trusted record of the user's email address from before the incident. Restore any address the attacker changed. If the password might have changed, confirm the owner controls the address before sending a password reset link.

### Accounts the attacker created

Review new accounts from the time your app was vulnerable, starting with admins. If your `User` entity has a `createdAt` field, use it to narrow the search.

Users created directly in the database bypass [signup hooks](../../features/auth/hooks.md) and email verification. Check for records your hooks normally create, like a billing customer or an onboarding row. For email signups, check your email logs for a verification message instead of relying on the account's verified flag. A missing record is a reason to investigate, not proof.

Block access to accounts you confirm the attacker created. Before deleting one, check what it owns. Wasp deletes the user's `Auth`, `AuthIdentity`, and `Session` rows along with the user. Your own relations determine what happens to other records.

### Your own tables {#your-own-tables}

- Undo unauthorized role changes and revoke API keys or access tokens the attacker created.
- Remove unauthorized webhooks and restore changed contact or payout details.
- Compare missing or reassigned records with a backup from before the incident. Restore the affected records without overwriting unrelated changes.

## 6. Find out what the attacker did {#find-out-what-the-attacker-did}

### Server logs

Wasp's default request logger shows the method, URL, status code, and response time, but not the user ID:

```
POST /auth/email/login 200 51.245 ms - 52
```

Search for requests to the routes in the bulletin or to sensitive routes in your app. Look for unexpected successes (`2xx`), bursts of requests, or activity outside normal hours. If your host records timestamps, IP addresses, or user agents, use them to group related requests.

### Requests and database changes

Match request times to `createdAt` and `updatedAt` values where your entities have them. For example, if a new user appeared right after a request that shouldn't create users, look for a signup request (`/auth/email/signup`, `/auth/username/signup`) or a social login callback around the same time.

If there's no matching request, check for gaps in your logs, background jobs, or imports before attributing the change to an attacker. Don't rely on [auth hook](../../features/auth/hooks.md) logs alone: they won't show activity that bypassed the hooks.

### Database query logs

Wasp doesn't log database queries by default. If you have query logs, look for writes to `Auth`, `AuthIdentity`, or `Session` that your app wouldn't normally make during those requests. Check for queries missing a filter your code normally adds, such as a user ID.

### Third-party services

Compare the same time window with your providers' records. Look for refunds, emails, file downloads, or spikes in API usage that match the suspicious requests.

## 7. Rotate secrets {#rotate-secrets}

If the attacker could read your server's environment variables, files, or configuration, replace the secrets they could access. Check `DATABASE_URL`, social login secrets like `GOOGLE_CLIENT_SECRET`, and API keys for services your app uses.

For each provider, replace the credential, update your [server environment variables](../../advanced/env-vars.md), and redeploy. Make sure the old credential no longer works.

If `JWT_SECRET` was exposed, generate a new value and redeploy. This invalidates outstanding email verification links, password reset links, and social login codes. Users will need to request new links or restart social login. **Changing `JWT_SECRET` doesn't log anyone out.** [Revoke sessions](#revoke-sessions) separately.

## 8. Tell your users {#tell-your-users}

If personal data might be involved, check who you must notify and by when. For example, the [EU's data breach guidance](https://www.edpb.europa.eu/sme-data-protection-guide/data-breaches_en) explains when the 72-hour deadline for notifying a data protection authority applies.

Tell affected users what happened, which data was involved, what you've done, and what they should do next. If they need to reset a password, tell them how. Contact them at an address you know they control.

## 9. Prevent it from happening again {#prevent-it-from-happening-again}

- Check for the same bug elsewhere in your app and add a regression test.
- Run [`wasp news`](../../advanced/cli.md) regularly for security updates.
- Automate database backups and keep logs long enough to investigate incidents. For sensitive actions like role changes and exports, record who did what and when.

If you found a vulnerability in Wasp itself, report it as described in our [security policy](https://github.com/wasp-lang/wasp/blob/main/SECURITY.md).
