import type {
  Action,
  GenericBackendOperation,
  Query,
} from "../../operations/rpc.js";
import type { _Awaited, _ReturnType } from "../../utils/types.js";
import type { ActionFor } from "../operations/actions.js";
import type { ActionOptions, QueryHookOptions } from "../operations/hooks.js";
import { useAction, useQuery } from "../operations/hooks.js";
import type { QueryFor } from "../operations/queries.js";

export type UseQueryFor<Operation extends GenericBackendOperation> = (
  queryFnArgs?: OperationInput<Operation>,
  options?: QueryHookOptions,
) => ReturnType<
  typeof useQuery<OperationInput<Operation>, OperationOutput<Operation>>
>;

export function makeUseQueryFor<Operation extends GenericBackendOperation>(
  query: QueryFor<Operation>,
): UseQueryFor<Operation> {
  // While `Operation` is generic, TypeScript can't tell that a Query without
  // input fits `useQuery`'s parameter, so we assert it.
  return (queryFnArgs, options) =>
    useQuery(
      query as Query<OperationInput<Operation>, OperationOutput<Operation>>,
      queryFnArgs,
      options,
    );
}

export type UseActionFor<Operation extends GenericBackendOperation> = (
  actionOptions?: ActionOptions<OperationInput<Operation>>,
) => ReturnType<
  typeof useAction<OperationInput<Operation>, OperationOutput<Operation>>
>;

export function makeUseActionFor<Operation extends GenericBackendOperation>(
  action: ActionFor<Operation>,
): UseActionFor<Operation> {
  // While `Operation` is generic, TypeScript can't tell that an Action without
  // input fits `useAction`'s parameter, so we assert it.
  return (actionOptions) =>
    useAction(
      action as Action<OperationInput<Operation>, OperationOutput<Operation>>,
      actionOptions,
    );
}

export type OperationInput<Operation extends GenericBackendOperation> =
  Parameters<Operation>[0];
export type OperationOutput<Operation extends GenericBackendOperation> =
  _Awaited<_ReturnType<Operation>>;
