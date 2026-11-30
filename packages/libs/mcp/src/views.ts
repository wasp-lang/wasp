// What the user-facing functions return to the consent page. Plain JSON,
// so they can travel through Wasp operations.

export type AuthorizeParams = {
  response_type?: string;
  client_id?: string;
  redirect_uri?: string;
  code_challenge?: string;
  code_challenge_method?: string;
  state?: string;
  resource?: string;
};

/** A valid request: what the consent page shows. */
export type AuthorizeRequestView = {
  ok: true;
  clientId: string;
  clientName: string;
  /** The domain the user is really trusting: the host of the client's metadata URL. */
  clientHost: string;
};

/** A problem the client should hear about: the page sends the browser to `redirectTo`. */
export type RedirectableAuthorizeError = {
  ok: false;
  redirectTo: string;
  error: string;
  errorDescription: string;
};

export type ToolErrorView = {
  code: string;
  message: string;
  nextStep?: string;
};
