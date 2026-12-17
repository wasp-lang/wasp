{{={= =}=}}
import { api, handleApiError } from '../../../client/api/index.js'
import { SuccessResponseSchema } from '@wasp/sdk-core'

// PUBLIC API
export async function verifyEmail(data: {
  token: string
}): Promise<{ success: boolean; reason?: string }> {
  try {
    const { success, reason } = await api.post('{= verifyEmailPath =}', {
      json: data,
    }).json(SuccessResponseSchema)
    return { success, reason }
  } catch (e) {
    throw handleApiError(e)
  }
}
