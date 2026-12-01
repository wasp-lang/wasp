import type { OperationCallOptions, OperationRoute } from '@wasp/lib-sdk-core'
import { toKyOptions } from '@wasp/lib-sdk-core/browser'
import { api, handleApiError } from '../../../api/index.js'
import { HttpMethod } from '../../index.js'
import { serialize, deserialize } from '../../../core/serialization/index.js'

// PRIVATE API
export async function callOperation(
  operationRoute: OperationRoute,
  args: any,
  options?: OperationCallOptions,
) {
  try {
    const serializedArgs = serialize(args)
    const json = await api.post(operationRoute.path, {
      json: serializedArgs,
      ...toKyOptions(options),
    }).json()
    return deserialize(json as any)
  } catch (error) {
    throw handleApiError(error)
  }
}
