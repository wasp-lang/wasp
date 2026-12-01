import type { Options as KyOptions } from "ky";
import type { OperationCallOptions } from "../../operations/rpc.js";

export function toKyOptions(
  options?: OperationCallOptions,
): Pick<KyOptions, "timeout"> {
  // Untyped callers can pass other values as the second argument (e.g.
  // `items.forEach(myAction)` passes the index), so we ignore them.
  if (typeof options !== "object" || options === null) {
    return {};
  }

  const { timeout } = options;
  // We leave out the options that weren't given, because ky reads an
  // `undefined` option as "use ky's default", which would override the
  // defaults of the `api` instance.
  return {
    ...(timeout !== undefined && { timeout }),
  };
}
