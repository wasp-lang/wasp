{{={= =}=}}
import { GitHub  } from 'arctic';

import { defineProvider } from '@wasp/lib-server';
import { env } from '../../../env.js';
import { getRedirectUriForCallback } from '../redirect.js';

const id = '{= providerId =}';
const displayName = '{= displayName =}';

const oAuthClient = new GitHub(
  env.GITHUB_CLIENT_ID,
  env.GITHUB_CLIENT_SECRET,
  // Without it, GitHub uses the first callback URL registered for the app.
  { redirectURI: getRedirectUriForCallback(id).toString() },
);

// PUBLIC API
export const github = defineProvider({
  id,
  displayName,
  oAuthClient,
});
