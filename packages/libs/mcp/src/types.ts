export type AuthorizeParams = {
  response_type?: string;
  client_id?: string;
  redirect_uri?: string;
  code_challenge?: string;
  code_challenge_method?: string;
  state?: string;
  resource?: string;
};

export type AuthorizeRequest = {
  ok: true;
  clientId: string;
  clientName: string;
  clientHost: string;
};

export type RedirectableAuthorizeError = {
  ok: false;
  redirectTo: string;
  error: string;
  errorDescription: string;
};

export type AuthorizeDescribeResult =
  | AuthorizeRequest
  | RedirectableAuthorizeError;

export type ToolError = {
  code: string;
  message: string;
  nextStep?: string;
};
