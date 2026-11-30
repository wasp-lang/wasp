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
  return (queryFnArgs, options) =>
    useQuery(query as QueryForOperation<Operation>, queryFnArgs, options);
}

export type UseActionFor<Operation extends GenericBackendOperation> = (
  actionOptions?: ActionOptions<OperationInput<Operation>>,
) => ReturnType<
  typeof useAction<OperationInput<Operation>, OperationOutput<Operation>>
>;

export function makeUseActionFor<Operation extends GenericBackendOperation>(
  action: ActionFor<Operation>,
): UseActionFor<Operation> {
  return (actionOptions) =>
    useAction(action as ActionForOperation<Operation>, actionOptions);
}

// `QueryFor` and `ActionFor` match these types, but TypeScript can't prove it
// while `Operation` is generic, because their variant for operations without
// input only fits once the input type is known.
type QueryForOperation<Operation extends GenericBackendOperation> = Query<
  OperationInput<Operation>,
  OperationOutput<Operation>
>;

type ActionForOperation<Operation extends GenericBackendOperation> = Action<
  OperationInput<Operation>,
  OperationOutput<Operation>
>;

export type OperationInput<Operation extends GenericBackendOperation> =
  Parameters<Operation>[0];
export type OperationOutput<Operation extends GenericBackendOperation> =
  _Awaited<_ReturnType<Operation>>;
