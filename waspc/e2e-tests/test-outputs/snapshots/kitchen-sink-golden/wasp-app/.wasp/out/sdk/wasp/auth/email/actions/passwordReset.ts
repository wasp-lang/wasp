import { api, handleApiError } from '../../../api/index.js';
import { SuccessResponseSchema } from '@wasp/lib-sdk-core';

// PUBLIC API
export async function requestPasswordReset(data: { email: string; }): Promise<{ success: boolean }> {
    try {
        const { success } = await api.post('/api/auth/email/request-password-reset', {
            json: data,
        }).json(SuccessResponseSchema);
        return { success };
    } catch (e) {
        throw handleApiError(e);
    }
}

// PUBLIC API
export async function resetPassword(data: { token: string; password: string; }): Promise<{ success: boolean }> {
    try {
        const { success } = await api.post('/api/auth/email/reset-password', {
            json: data,
        }).json(SuccessResponseSchema);
        return { success };
    } catch (e) {
        throw handleApiError(e);
    }
}
