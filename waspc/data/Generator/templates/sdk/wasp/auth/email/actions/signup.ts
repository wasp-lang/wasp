{{={= =}=}}
import { api, handleApiError } from '../../../client/api/index.js';
import { SuccessResponseSchema } from '@wasp/sdk-core';
{=# isEmailUserSignupFieldsDefined =}
import type { UserEmailSignupFields } from '../../providers'
{=/ isEmailUserSignupFieldsDefined =}

// PRIVATE API
export type EmailSignupData = {
  email: string
  password: string
}{=# isEmailUserSignupFieldsDefined =} & UserEmailSignupFields{=/ isEmailUserSignupFieldsDefined =}

// PUBLIC API
export async function signup(data: EmailSignupData): Promise<{ success: boolean }> {
  try {
    const { success } = await api.post('{= signupPath =}', {
      json: data,
    }).json(SuccessResponseSchema);
    return { success };
  } catch (e) {
    throw handleApiError(e);
  }
}
