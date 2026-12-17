{{={= =}=}}
import { api, handleApiError } from '../../../client/api/index.js';
import { initSession } from '@wasp/sdk-core/browser';
import { SessionResponseSchema } from '@wasp/sdk-core';

// PUBLIC API
export async function login(data: { email: string; password: string }): Promise<void> {
    try {
        const { sessionId } = await api.post('{= loginPath =}', {
            json: data,
        }).json(SessionResponseSchema);
        await initSession(sessionId);
    } catch (e) {
        throw handleApiError(e);
    }
}
