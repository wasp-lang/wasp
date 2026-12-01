import type { Options as KyOptions } from "ky";
import type { OperationCallOptions } from "../../operations/rpc.js";

export function toKyOptions(
  options: OperationCallOptions = {},
): Pick<KyOptions, "timeout"> {
  const { timeout } = options;
  // We leave out the options that weren't given, because ky reads an
  // `undefined` option as "use ky's default", which would override the
  // defaults of the `api` instance.
  return {
    ...(timeout !== undefined && { timeout }),
  };
}
