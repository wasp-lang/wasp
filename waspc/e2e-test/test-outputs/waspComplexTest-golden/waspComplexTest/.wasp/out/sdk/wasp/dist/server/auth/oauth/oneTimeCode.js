import { createJWT, validateJWT, TimeSpan } from '../../../auth/jwt.js';
const ONE_TIME_CODE_JWT_PURPOSE = 'oauth-one-time-code';
export const tokenStore = createTokenStore();
function createTokenStore() {
    const usedTokens = new Map();
    const validFor = new TimeSpan(1, 'm'); // 1 minute
    const cleanupAfter = 1000 * 60 * 60; // 1 hour
    function createToken(userId) {
        return createJWT(ONE_TIME_CODE_JWT_PURPOSE, {
            id: userId,
        }, {
            expiresIn: validFor,
        });
    }
    async function verifyToken(token) {
        const { id } = await validateJWT(ONE_TIME_CODE_JWT_PURPOSE, token);
        if (typeof id !== 'string') {
            throw new Error('Invalid one-time code');
        }
        return { id };
    }
    function isUsed(token) {
        return usedTokens.has(token);
    }
    function markUsed(token) {
        usedTokens.set(token, Date.now());
        cleanUp();
    }
    function cleanUp() {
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
//# sourceMappingURL=oneTimeCode.js.map