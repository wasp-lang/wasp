import * as jwt from 'oslo/jwt';
import { config } from 'wasp/server';
const JWT_SECRET = new TextEncoder().encode(config.auth.jwtSecret);
const JWT_ALGORITHM = 'HS256';
// PRIVATE API
// The purpose stops a token made for one flow from being used in another.
//
// FIXME: JWT best practices recommend using the `typ` header for this (see
// https://www.rfc-editor.org/rfc/rfc8725#section-3.11), but `oslo` only accepts
// `typ: "JWT"`, so we use `aud` instead. We should migrate off `oslo` and use `typ`.
export function createJWT(purpose, data, options) {
    var _a;
    return jwt.createJWT(JWT_ALGORITHM, JWT_SECRET, data, Object.assign(Object.assign({}, options), { audiences: [...((_a = options === null || options === void 0 ? void 0 : options.audiences) !== null && _a !== void 0 ? _a : []), purpose] }));
}
// PRIVATE API
export async function validateJWT(purpose, token) {
    const { payload, audiences } = await jwt.validateJWT(JWT_ALGORITHM, JWT_SECRET, token);
    if (!(audiences === null || audiences === void 0 ? void 0 : audiences.includes(purpose))) {
        throw new Error("Invalid JWT purpose");
    }
    return payload;
}
// PRIVATE API
export { TimeSpan } from 'oslo';
//# sourceMappingURL=jwt.js.map