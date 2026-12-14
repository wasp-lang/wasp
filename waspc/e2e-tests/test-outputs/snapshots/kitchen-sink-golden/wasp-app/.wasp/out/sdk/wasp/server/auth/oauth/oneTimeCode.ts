import { createJWT, validateJWT, TimeSpan } from '../../../auth/jwt.js'

const ONE_TIME_CODE_JWT_PURPOSE = 'oauth-one-time-code';

export const tokenStore = createTokenStore();

function createTokenStore() {
  const usedTokens = new Map<string, number>();

  const validFor = new TimeSpan(1, 'm') // 1 minute
  const cleanupAfter = 1000 * 60 * 60; // 1 hour

  function createToken(userId: string): Promise<string> {
    return createJWT(
      ONE_TIME_CODE_JWT_PURPOSE,
      {
        id: userId,
      },
      {
        expiresIn: validFor,
      }
    );
  }

  async function verifyToken(token: string): Promise<{ id: string }> {
    const { id } = await validateJWT<{ id: unknown }>(ONE_TIME_CODE_JWT_PURPOSE, token);

    if (typeof id !== 'string') {
      throw new Error('Invalid one-time code');
    }

    return { id };
  }

  function isUsed(token: string): boolean {
    return usedTokens.has(token);
  }

  function markUsed(token: string): void {
    usedTokens.set(token, Date.now());
    cleanUp();
  }

  function cleanUp(): void {
    const now = Date.now();
    for (const [token, timestamp] of usedTokens.entries()) {
      if (now - timestamp > cleanupAfter) {
        usedTokens.delete(token);
      }
    }
  }

  return {
    createToken,
    verifyToken,
    isUsed,
    markUsed,
  };
}
