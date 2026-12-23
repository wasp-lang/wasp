---
title: Responding to a security incident
sidebar_label: Responding to an incident
description: How to stop an attack on your Wasp app, preserve evidence, find what the attacker reached, and clean up after them.
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Responding to a security incident

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.26" }} />

This guide walks you through what to do when your Wasp app might have been compromised: a vulnerability affected your app, whether in Wasp, a dependency, or your own code, or you've noticed activity you can't explain.

:::tip Coming from a Wasp security bulletin?
Follow the bulletin's instructions first. It tells you how to patch your app, which urgent measures that vulnerability needs (like logging out every user), and which accounts, routes, and tables to focus on in the steps below.
:::

Go through the steps in order:

1. [Stop the attack](#stop-the-attack).
2. [Preserve evidence](#preserve-evidence) before you change anything.
3. [Find the breaches](#find-the-breaches): every account, record, and service the attacker reached.
4. [Remove the breaches and leftovers](#remove-the-breaches-and-leftovers), like accounts or login methods the attacker added.
5. [Rotate secrets](#rotate-secrets).
6. [Tell your users](#tell-your-users).

Most steps need access to your production database. If you haven't done that before, follow [Connect to your production database](../deployment/database/connect-to-production.md).

## 1. Stop the attack {#stop-the-attack}

Close the hole: deploy the patch or workaround, and confirm it's live in production. If you're following a Wasp security bulletin, use its instructions. If you can't patch yet, turn off the affected feature, or take the app offline, until you can.

Patching stops new attacks, but might not end the access the attacker already got, like an active session or a leaked API key. Most of it you'll find and remove in the next steps, but some things can't wait.

:::warning Some things can't wait
Once the patch is live, do these right away:

1. **Take the urgent measures from the bulletin**. They depend on the vulnerability, so the bulletin tells you which ones apply and how. For example, this might include logging out all users or disabling a compromised feature.
2. **Replace any secrets that might have leaked.** Create a new credential with the provider, update your server's environment variables, and redeploy. Then revoke the old credential with the provider, and make sure it no longer works: some providers keep both active until you do. You'll check the rest of your secrets later.
3. **Check your notification deadlines.** If personal data might have been exposed, changed, or lost, find out who you have to notify, and by when. Depending on where you and your users are, there may be legal deadlines, and some start counting as soon as you find out. For example, the [EU's data breach guidance](https://www.edpb.europa.eu/sme-data-protection-guide/data-breaches_en) explains when you have to notify a data protection authority within 72 hours. If a deadline comes up before you're done with the next steps, notify with what you know so far.
:::

## 2. Preserve evidence {#preserve-evidence}

Cleaning up removes the records that tell you what happened. Before you delete or change anything:

- **Back up your database.** Run `pg_dump` as shown in [Change data safely](../deployment/database/connect-to-production.md#change-data-safely), so you get a file you can [restore locally](#investigate-on-the-backup) later. A provider snapshot works too, if you can restore it to a separate database.
- **Export your logs.** Many hosting platforms keep logs only for a few days. Export your server logs, and any request or database logs your providers keep, before they expire. Like the backup, store them where only the people investigating can access them.
- **Start a timeline.** Write down when you found out about the incident, when the vulnerable version was deployed, when you patched it, when you took the backup, your notification deadlines, and each step you take from now on, all in the same time zone.

## 3. Find the breaches {#find-the-breaches}

Work out everything the attacker could have used or changed: accounts, records, files, and services. Don't change anything yet. Make a list, and clean it all up in the [next step](#remove-the-breaches-and-leftovers).

### Investigate on the backup {#investigate-on-the-backup}

Run your queries against the backup from [step 2](#preserve-evidence), not against production. It doesn't change as your users keep using the app or as you clean up, and nothing you run there can break production. It doesn't show what happened after you took it, so check your logs for that.

Restore it into a throwaway local database, for example with Docker. If the attacker could write to your database, the backup might contain malicious SQL that runs when you restore it, so don't restore it into a database you care about:

```bash
docker run --rm --name incident-db --env POSTGRES_PASSWORD=postgres --publish 127.0.0.1:5433:5432 --detach postgres
until docker exec incident-db pg_isready --host 127.0.0.1; do sleep 1; done
pg_restore --no-owner --dbname 'postgresql://postgres:postgres@localhost:5433/postgres' backup.dump
```

Check that `pg_restore` finished without errors, then connect to the database with `psql 'postgresql://postgres:postgres@localhost:5433/postgres'`.

Your backup holds personal data, so keep this database on your machine. When you're done, delete it with `docker stop incident-db`.

### How to investigate

- **Start with the exposure window.** Look for uses of the exploit between when you deployed the vulnerable version and when you patched it. Then follow anything you find past the patch too, since the attacker might still have access.
- **Learn what the exploit looks like.** Find out what traces it leaves in your logs and database, then search your backup and exported logs for them. Security teams call these traces _indicators of compromise_. If you're following a Wasp security bulletin, it tells you what they are. Otherwise, reproduce the exploit locally on the vulnerable version and see what it leaves behind.
- **Look for records your app wouldn't create.** Your app's normal flows leave a predictable trail, so a record without one is suspicious. For example, a user with no signup request, or a verified email address with no verification email sent.
- **Follow the trail.** Once you confirm one bad account, IP address, or record, look for everything related to it, and repeat.
- **Grade what you find.** Sort each account and record into "confirmed", "suspected", and "no evidence found", and write down why.

For example, say a `get-foo` route had a vulnerability that let attackers create user accounts:

1. You reproduce it locally, and see that it leaves a `get-foo` request in the logs, and a new user without a signup request.
2. You list all users created in the exposure window.
3. You compare their creation times with the logs. Users created right after a `get-foo` request, with no matching signup request, are suspects.
4. You look up the IP addresses behind those requests, and check what else came from them. This leads you to two more accounts.
5. You check what all of these accounts did, including after the patch.
6. You grade each account, and move on to cleaning up.

The rest of this section lists the places to look. The SQL in this guide works with [Wasp auth's tables](../../features/auth/entities.md#entities-explained). If your app doesn't use Wasp auth, skip it.

### Server logs

Wasp's server logs one line per request, with its method, URL, status code, and response time. It doesn't log which user made the request:

```
POST /auth/email/login 200 51.245 ms - 52
```

Search for requests to the routes named in the bulletin, or to your app's sensitive routes. Look for requests that succeeded (`2xx`) when they shouldn't have, bursts of requests, and activity at unusual times. If your hosting platform also records timestamps, IP addresses, or user agents, use them to group requests that came from the same client. IP addresses can be shared, so treat a match as a lead, not as proof.

### Requests and database changes

Compare when requests came in with when records changed in your database, using `createdAt` and `updatedAt` fields if your entities have them. For example, a new user should come with a signup request (`/auth/email/signup`, `/auth/username/signup`) or a social login callback. If it appeared right after a request that shouldn't create users, that's a strong sign of abuse.

If a change has no matching request at all, rule out gaps in your logs, background jobs, and imports before blaming an attacker.

### Database query logs

Wasp doesn't log database queries by default, but your database provider might. If you have query logs, look for writes to the [`Auth`](../../features/auth/entities.md#auth-entity-), [`AuthIdentity`](../../features/auth/entities.md#authidentity-entity-), or [`Session`](../../features/auth/entities.md#session-entity-) tables outside of login and signup, and for queries missing a filter your code always adds, like a user ID.

### Login identities

Each [`AuthIdentity`](../../features/auth/entities.md#authidentity-entity-) row is a way to log in to an account: an email and password, a username and password, or a social login. If the attacker added one to an account, they can log in as that user whenever they want.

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

Your own code might add identities too, so compare the results with your signup records or a backup from before the incident.

An account with a single identity can still be compromised, if the attacker changed it. For email logins, compare the identity's `providerUserId` (the email address) with a record of the user's address from before the incident.

### Accounts the attacker created

Look at the accounts created during the exposure window, starting with admins. If your `User` entity has a `createdAt` field, use it to narrow the search.

If the attacker created accounts by writing to the database directly, those accounts skipped your normal signup:

- **Your [auth hooks](../../features/auth/hooks.md) didn't run for them.** Anything your hooks always create on signup, like a customer in your payment provider or an onboarding row, will be missing. A missing record doesn't prove an account is malicious, but it's a good reason to look closer.
- **They skipped email verification, but might look verified.** The attacker could set the account's verified flag themselves. Check your email provider's logs for a verification email instead.

### What the affected accounts could do

The attacker could do anything an affected account can, so for each one, check what it did in your app:

- **Can it manage users?** Look for new admins, invitations, role changes, and password resets. Any account the attacker could have taken over this way is affected too.
- **Can it read or change other users' data?** Look for exports, deletions, and changes of ownership. A single compromised admin can mean everyone's data was exposed.
- **Can it send emails, issue refunds, or spend money?** Check those services' records for activity the account's owner doesn't recognize.

### Third-party services

The attacker might have done things outside your database too. Check your providers' records for the exposure window: refunds and subscription changes, emails sent from your domain, file downloads, or spikes in API usage.

## 4. Remove the breaches and leftovers {#remove-the-breaches-and-leftovers}

Go through what you found in the previous step, starting with what you've confirmed, and undo it in production. Before each `DELETE` or `UPDATE`, [preview the rows and use a transaction](../deployment/database/connect-to-production.md#change-data-safely).

### Extra login identities

Once you've confirmed an identity doesn't belong to the user, delete it:

```sql
DELETE FROM "AuthIdentity"
WHERE "providerName" = '<provider-name>' AND "providerUserId" = '<provider-user-id>';
```

### Changed login details

If the attacker changed an account's email address, restore the old one. Make sure the owner controls the address before you send them a password reset link.

If the attacker might know the account's password, because they changed it or it leaked, their password keeps working until the owner resets it. Until then, block logins to the account, for example with an [`onBeforeLogin` hook](../../features/auth/hooks.md#executing-code-before-the-user-logs-in) that rejects it.

### Accounts the attacker created

Block access to the accounts you confirm the attacker created. Before you delete one, check what else it owns: deleting a user also deletes its `Auth`, `AuthIdentity`, and `Session` rows, but your own relations decide what happens to the rest of its records.

### Your own tables

Check that the affected accounts still have only the access you gave them, and undo anything the attacker changed:

- Revert unauthorized role changes, and revoke API keys or access tokens the attacker created.
- Remove webhooks they added, and restore changed contact or payout details.
- Compare missing or reassigned records with a backup from before the incident. Restore the affected records without overwriting legitimate changes made since.

### Log out users {#log-out-users}

Removing a login identity, or changing an account's details in the database, doesn't end the sessions already created with it. Wasp's email password reset does log the user out, but only once the owner completes it. Once you've removed the attacker's access, log the affected users out, even if you already did earlier.

Don't wait for the attacker's sessions to expire. Wasp sessions last 30 days, and extend every time they're used again. If the attacker could write to your database, they could also set any expiration date.

Wasp stores sessions in the database, so deleting a session logs it out immediately. If you know which accounts were affected, [log out only those users](#log-out-specific-users), so your other users aren't bothered. If you can't narrow it down, or the attacker could write to your database, [log out all users](#log-out-all-users).

If your app uses [WebSockets](../../features/websockets.md), Wasp only checks the session when a socket connects, so open sockets stay logged in. Restart your server to close them.

#### Log out specific users {#log-out-specific-users}

In Wasp's [auth tables](../../features/auth/entities.md#entities-explained), `Session.userId` holds the ID of the user's `Auth` row, not the user's own ID, so the query goes through `Auth` to match your users. Write the user IDs as numbers (`42`) or in single quotes (`'abc'`), depending on your `User` entity's ID type:

```sql
DELETE FROM "Session"
WHERE "userId" IN (
  SELECT "id" FROM "Auth" WHERE "userId" IN (<user-id-1>, <user-id-2>)
);
```

#### Log out all users {#log-out-all-users}

This ends every session in your app, so all your users will have to log in again:

```sql
DELETE FROM "Session";
```

## 5. Rotate secrets {#rotate-secrets}

If the attacker could read your server's environment variables, files, or configuration, assume they have every secret in there, and replace them. That includes `DATABASE_URL`, `JWT_SECRET`, social login secrets like `GOOGLE_CLIENT_SECRET`, and API keys for the services your app uses.

For each one, create a new credential with the provider (for `JWT_SECRET`, generate a new random value), update your [server's environment variables](../../advanced/env-vars.md), redeploy, and make sure the old credential no longer works.

Changing `JWT_SECRET` makes the email verification and password reset links you already sent stop working, so users have to request new ones.

Changing your database's password doesn't close connections that are already open with it. Once your app uses the new credentials, close the remaining connections of the old database user:

```sql
SELECT pg_terminate_backend(pid)
FROM pg_stat_activity
WHERE usename = '<old-database-user>' AND pid <> pg_backend_pid();
```

## 6. Tell your users {#tell-your-users}

If you have to notify anyone else, like a data protection authority, do it by the deadlines you noted at the start.

Tell the affected users what happened, which of their data was involved, what you've done about it, and what they should do now, like resetting their password. Contact them at an address you know they control, not one the attacker might have changed.

## 7. Prevent it from happening again {#prevent-it-from-happening-again}

- **Fix the root cause everywhere.** Once you know what went wrong, look for the same pattern elsewhere in your app, and add a regression test.
- **Keep up to date.** Update Wasp when a new version comes out, especially if it fixes a security issue, and keep your app's npm dependencies up to date too. Tools like [Dependabot](https://docs.github.com/en/code-security/dependabot) or `npm audit` tell you when one of them has a known vulnerability.
- **Hear about security updates.** We announce Wasp's security updates in several places: the Wasp CLI will notify you of important security news while working (or ask for them explicitly with <InlineWaspCommand command="wasp news" />), and we publish [security advisories on GitHub](https://github.com/wasp-lang/wasp/security/advisories). We also announce all news on our [Discord server](https://discord.gg/rzdnErX).
- **Keep what you'd need next time.** Automate your database backups, keep logs long enough to investigate an incident, and record who did what for sensitive actions like role changes and exports.

If you found a vulnerability in Wasp itself, report it as described in our [security policy](https://github.com/wasp-lang/wasp/blob/main/SECURITY.md).
