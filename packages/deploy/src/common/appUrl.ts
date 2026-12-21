/**
 * The address of the app, which is the value of both `WASP_WEB_CLIENT_URL` and
 * `WASP_SERVER_URL`.
 *
 * @param clientBaseDir The value of `client.baseDir`, e.g. `/my-app`.
 */
export function getAppUrl(origin: string, clientBaseDir: string): string {
  return `${origin}${withoutTrailingSlash(clientBaseDir)}`;
}

function withoutTrailingSlash(path: string): string {
  return path.replace(/\/+$/, "");
}
