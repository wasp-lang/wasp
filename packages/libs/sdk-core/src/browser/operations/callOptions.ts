import type { Options as KyOptions } from "ky";
import type { OperationCallOptions } from "../../operations/rpc.js";

/**
 * Converts the options of an operation call into ky request options.
 *
 * It leaves out the options that weren't given, because ky reads an
 * `undefined` option as "use ky's default", which would override the defaults
 * of the `api` instance (e.g., its disabled timeout).
 */
export function toKyOptions(
  options: OperationCallOptions = {},
): Pick<KyOptions, "timeout" | "signal"> {
  const { timeout, signal } = options;
  return {
    ...(timeout !== undefined && { timeout }),
    ...(signal !== undefined && { signal }),
  };
}
