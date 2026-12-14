import type { Request, Response } from 'express';
import { validateJWT } from 'wasp/server/auth/jwt';
import {
  createInvalidCredentialsError,
  createProviderId,
  findAuthIdentity,
  findAuthWithUserBy,
  getProviderDataWithPassword,
  updateAuthIdentityProviderData,
} from 'wasp/server/auth/utils';
import { EMAIL_VERIFICATION_JWT_PURPOSE } from 'wasp/server/auth';
import { HttpError } from "wasp/errors";
import { onAfterEmailVerifiedHook } from '../../hooks.js';


export async function verifyEmail(
    req: Request<{ token: string }>,
    res: Response,
): Promise<void> {
    const { token } = req.body;
    const { email } = await validateJWT<{ email: string }>(EMAIL_VERIFICATION_JWT_PURPOSE, token)
        .catch(() => {
            throw new HttpError(400, "Email verification failed, invalid token");
        });

    const providerId = createProviderId('email', email);
    const authIdentity = await findAuthIdentity(providerId);
    if (!authIdentity) {
        throw new HttpError(400, "Email verification failed, invalid token");
    }

    const providerData = getProviderDataWithPassword<'email'>(authIdentity.providerData);

    await updateAuthIdentityProviderData(providerId, providerData, {
        isEmailVerified: true,
    });

    const auth = await findAuthWithUserBy({ id: authIdentity.authId })

    if (auth === null) {
        throw createInvalidCredentialsError();
    }

    await onAfterEmailVerifiedHook({ req, email, user: auth.user });

    res.json({ success: true });
};

