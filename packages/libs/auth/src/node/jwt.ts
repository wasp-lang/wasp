import { type JWTAlgorithm, createJWT, validateJWT } from "oslo/jwt";

/**
 * Creates helper functions for creating and validating JWT tokens.
 *
 * @param JWT_SECRET Secret used to sign the JWT token.
 * @param JWT_ALGORITHM Algorithm used to sign the JWT token.
 * @returns An object containing `createJWT` and `validateJWT` functions.
 */
export function createJWTHelpers(
  JWT_SECRET: Uint8Array,
  JWT_ALGORITHM: JWTAlgorithm,
) {
  // The purpose stops a token made for one flow from being used in another.
  //
  // FIXME: JWT best practices recommend using the `typ` header for this (see
  // https://www.rfc-editor.org/rfc/rfc8725#section-3.11), but `oslo` only accepts
  // `typ: "JWT"`, so we use `aud` instead. We should migrate off `oslo` and use `typ`.
  return {
    /**
     * Creates a JWT token with the given payload and options.
     * @param purpose What the token is for. It's only valid for this purpose.
     * @param data The payload to include in the JWT token.
     * @param options Additional options for `oslo/jwt`'s `createJWT` function.
     * @returns The created JWT token.
     */
    createJWT: (
      purpose: string,
      data: Parameters<typeof createJWT>[2],
      options: Parameters<typeof createJWT>[3],
    ): Promise<string> => {
      return createJWT(JWT_ALGORITHM, JWT_SECRET, data, {
        ...options,
        audiences: [...(options?.audiences ?? []), purpose],
      });
    },
    /**
     * Validates a JWT token and returns its payload if valid.
     * @param purpose The purpose that the token must have been created for.
     * @param token
     * @returns The payload of the JWT token.
     * @throws If the token is invalid, expired, or made for another purpose.
     */
    validateJWT: async <T>(purpose: string, token: string): Promise<T> => {
      const { payload, audiences } = await validateJWT(
        JWT_ALGORITHM,
        JWT_SECRET,
        token,
      );
      if (!audiences?.includes(purpose)) {
        throw new Error("Invalid JWT purpose");
      }
      return payload as T;
    },
  };
}

export { TimeSpan } from "oslo";
