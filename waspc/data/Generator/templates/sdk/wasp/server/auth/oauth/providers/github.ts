{{={= =}=}}
import { GitHub  } from 'arctic';

import { defineProvider } from '@wasp/lib-server';
import { getRedirectUriForCallback } from '../redirect.js';
import { env } from '../../../env.js';

const id = '{= providerId =}';
const displayName = '{= displayName =}';

const oAuthClient = new GitHub(
  env.GITHUB_CLIENT_ID,
  env.GITHUB_CLIENT_SECRET,
  { redirectURI: getRedirectUriForCallback(id).toString() },
);

// PUBLIC API
export const github = defineProvider({
  id,
  displayName,
  oAuthClient,
});
