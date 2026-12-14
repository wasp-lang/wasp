import * as jwt from 'oslo/jwt'
import { config } from 'wasp/server'

const JWT_SECRET = new TextEncoder().encode(config.auth.jwtSecret)
const JWT_ALGORITHM = 'HS256'

// The purpose stops a token made for one flow from being used in another.
//
// FIXME: JWT best practices recommend using the `typ` header for this (see
// https://www.rfc-editor.org/rfc/rfc8725#section-3.11), but `oslo` only accepts
// `typ: "JWT"`, so we use `aud` instead. We should migrate off `oslo` and use `typ`.

// PRIVATE API
export function createJWT(
  purpose: string,
  data: Parameters<typeof jwt.createJWT>[2],
  options: Parameters<typeof jwt.createJWT>[3],
): Promise<string> {
  return jwt.createJWT(JWT_ALGORITHM, JWT_SECRET, data, {
    ...options,
    audiences: [...(options?.audiences ?? []), purpose],
  })
}

// PRIVATE API
export async function validateJWT<Payload>(purpose: string, token: string): Promise<Payload> {
  const { payload, audiences } = await jwt.validateJWT(JWT_ALGORITHM, JWT_SECRET, token)
  if (!audiences?.includes(purpose)) {
    throw new Error("Invalid JWT purpose")
  }
  return payload as Payload
}

// PRIVATE API
export { TimeSpan } from 'oslo'
