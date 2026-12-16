export { type GetPasswordResetEmailContentFn, type GetVerificationEmailContentFn } from '@wasp.sh/lib-sdk-core/node'

export {
    createEmailVerificationLink,
    sendEmailVerificationEmail,
    createPasswordResetLink,
    sendPasswordResetEmail,
    isEmailResendAllowed,
} from './utils.js'
// PRIVATE API (server)
export { EMAIL_VERIFICATION_JWT_PURPOSE, PASSWORD_RESET_JWT_PURPOSE } from './utils.js'
export { ensureValidEmail } from '@wasp.sh/lib-sdk-core'
