import {
  type MutationFunction,
  type QueryClient,
  type QueryKey,
  useQuery as rqUseQuery,
  useMutation,
  type UseMutationOptions,
  useQueryClient,
  type UseQueryResult,
} from "@tanstack/react-query";
import type { HttpError } from "../../HttpError.js";
import type {
  Action,
  OperationCallOptions,
  Query,
} from "../../operations/rpc.js";
import type { IfAny } from "../../utils/types.js";
import { reportClientError } from "../errors.js";
import { makeQueryCacheKey } from "./queries.js";
export { configureQueryClient } from "./queryClient.js";

/**
 * Options for the `useQuery` hook: React Query's `useQuery` options, plus the
 * `timeout` for each call of the Query.
 */
export type QueryHookOptions = {
  timeout?: OperationCallOptions["timeout"];
  [reactQueryOption: string]: any;
};

export function useQuery<Input, Output>(
  query: Query<Input, Output>,
  queryFnArgs?: Input,
  options?: QueryHookOptions,
): UseQueryResult<Output, HttpError | Error> {
  if (typeof query !== "function") {
    throw new TypeError("useQuery requires queryFn to be a function.");
  }

  if (!query.queryCacheKey) {
    throw new TypeError(
      "queryFn needs to have queryCacheKey property defined.",
    );
  }

  const { timeout, ...rqOptions } = options ?? {};

  return rqUseQuery({
    // todo: The full queryCacheKey is constructed in two places, both here and
    // inside the Query. See https://github.com/wasp-lang/wasp/issues/2017
    // FIXME: query fns don't handle the `undefined` case correctly
    // https://github.com/wasp-lang/wasp/issues/2017
    queryKey: makeQueryCacheKey(query, queryFnArgs as Input),
    // FIXME: query fns don't handle the `undefined` case correctly
    // https://github.com/wasp-lang/wasp/issues/2017
    queryFn: () => query(queryFnArgs as Input, { timeout }),
    ...rqOptions,
  });
}

/**
 * A hook for adding extra behavior to a Wasp Action (e.g., optimistic updates).
 *
 * @param actionFn The Wasp Action you wish to enhance/decorate.
 * @param actionOptions An options object for enhancing/decorating the given Action.
 * @returns A decorated Action with added behavior. It takes the same payload as
 * the Action, but no call options: `actionOptions` sets them for every call.
 */
export function useAction<Input = unknown, Output = unknown>(
  actionFn: Action<Input, Output>,
  actionOptions?: ActionOptions<Input>,
): UseActionResult<Input, Output> {
  const queryClient = useQueryClient();
  const callOptions: OperationCallOptions = { timeout: actionOptions?.timeout };

  let mutationFn: MutationFunction<Output, Input> = (args) =>
    actionFn(args, callOptions);
  let options = {};
  if (actionOptions?.optimisticUpdates) {
    const optimisticUpdatesDefinitions = actionOptions.optimisticUpdates.map(
      translateToInternalDefinition,
    );
    mutationFn = makeOptimisticUpdateMutationFn(
      actionFn,
      optimisticUpdatesDefinitions,
      callOptions,
    );
    options = makeRqOptimisticUpdateOptions(
      queryClient,
      optimisticUpdatesDefinitions,
    );
  }

  // NOTE: We decided to hide React Query's extra mutation features (e.g.,
  // isLoading, onSuccess and onError callbacks, synchronous mutate) and only
  // expose a simple async function whose API matches the original Action.
  // We did this to avoid cluttering the API with stuff we're not sure we need
  // yet (e.g., isLoading), to postpone the action vs mutation dilemma, and to
  // clearly separate our opinionated API from React Query's lower-level
  // advanced API (which users can also use)
  const mutation = useMutation(mutationFn, options);

  // This assertion is necessary because, when the Input is void, we want to
  // present the function as not accepting a payload (which isn't consistent
  // with how it's defined).
  return ((args: Input) => mutation.mutateAsync(args)) as UseActionResult<
    Input,
    Output
  >;
}

/**
 * The function returned by `useAction`. It's called like the Action, but
 * without call options, which `useAction` takes in its options instead.
 */
export type UseActionResult<Input, Output> = IfAny<
  Input,
  (args?: any) => Promise<Output>,
  [Input] extends [never]
    ? (args?: unknown) => Promise<Output>
    : [Input] extends [void]
      ? () => Promise<Output>
      : (args: Input) => Promise<Output>
>;

// todo: Improve this type. Details here:
// https://github.com/wasp-lang/wasp/issues/2017
/**
 * A documented (public) way to define optimistic updates.
 */
export type OptimisticUpdateDefinition<ActionInput, CachedData> = {
  getQuerySpecifier: GetQuerySpecifier<ActionInput, CachedData>;
  updateQuery: UpdateQuery<ActionInput, CachedData>;
};

/**
 * An options object passed into the `useAction` hook and used to enhance the
 * action with extra options.
 *
 */
export type ActionOptions<ActionInput> = {
  optimisticUpdates?: OptimisticUpdateDefinition<ActionInput, any>[];
  timeout?: OperationCallOptions["timeout"];
};

/**
 * A function that takes an item and returns a Wasp Query specifier.
 */
type GetQuerySpecifier<ActionInput, CachedData> = (
  item: ActionInput,
  // `any` so that it accepts every Query, both with and without input.
) => QuerySpecifier<any, CachedData>;

// todo: Improve the type's signature for when the cache is empty. Details here:
// https://github.com/wasp-lang/wasp/issues/2017
/**
 * A function that takes an item and the previous state of the cache, and returns
 * the desired (new) state of the cache.
 */
type UpdateQuery<ActionInput, CachedData> = (
  item: ActionInput,
  oldData: CachedData | undefined,
) => CachedData;

// todo: Improve this type signature. Details here:
// https://github.com/wasp-lang/wasp/issues/2017
/**
 * A public query specifier used for addressing Wasp queries. See our docs for details:
 * https://wasp.sh/docs/features/data/operations/actions#the-useaction-hook-and-optimistic-updates
 */
type QuerySpecifier<Input, Output> = [Query<Input, Output>, ...any[]];

/**
 * An internal (undocumented, private, desugared) way of defining optimistic updates.
 */
type InternalOptimisticUpdateDefinition<ActionInput, CachedData> = {
  getQueryKey: (item: ActionInput) => QueryKey;
  updateQuery: UpdateQuery<ActionInput, CachedData>;
};

/**
 * An UpdateQuery function "instantiated" with a specific item. It only takes
 * the current state of the cache and returns the desired (new) state of the
 * cache.
 */
type SpecificUpdateQuery<CachedData> = (
  oldData: CachedData | undefined,
) => CachedData;

/**
 * A specific, "instantiated" optimistic update definition which contains a
 * fully-constructed query key and a specific update function.
 */
export type SpecificOptimisticUpdateDefinition<Item> = {
  queryKey: QueryKey;
  updateQuery: SpecificUpdateQuery<Item>;
};

/**
 * The cache snapshot taken before applying optimistic updates, used for
 * rolling them back when the Action fails.
 */
type OptimisticUpdateContext<CachedData> = {
  previousData: Map<QueryKey, CachedData | undefined>;
};

type InternalAction<Input, Output> = Action<Input, Output> & {
  internal<CachedData extends unknown>(
    item: Input,
    optimisticUpdateDefinitions: SpecificOptimisticUpdateDefinition<CachedData>[],
    callOptions?: OperationCallOptions,
  ): Promise<Output>;
};

/**
 * Translates/Desugars a public optimistic update definition object into a
 * definition object our system uses internally.
 *
 * @param publicOptimisticUpdateDefinition An optimistic update definition
 * object that's a part of the public API:
 * https://wasp.sh/docs/features/data/operations/actions#the-useaction-hook-and-optimistic-updates
 * @returns An internally-used optimistic update definition object.
 */
function translateToInternalDefinition<Item, CachedData>(
  publicOptimisticUpdateDefinition: OptimisticUpdateDefinition<
    Item,
    CachedData
  >,
): InternalOptimisticUpdateDefinition<Item, CachedData> {
  const { getQuerySpecifier, updateQuery } = publicOptimisticUpdateDefinition;

  const definitionErrors: string[] = [];
  if (typeof getQuerySpecifier !== "function") {
    definitionErrors.push("`getQuerySpecifier` is not a function.");
  }
  if (typeof updateQuery !== "function") {
    definitionErrors.push("`updateQuery` is not a function.");
  }
  if (definitionErrors.length) {
    throw new TypeError(
      `Invalid optimistic update definition: ${definitionErrors.join(", ")}.`,
    );
  }

  return {
    getQueryKey: (item) => getRqQueryKeyFromSpecifier(getQuerySpecifier(item)),
    updateQuery,
  };
}

/**
 * Creates a function that performs an action while telling it about the
 * optimistic updates it caused.
 *
 * @param actionFn The Wasp Action.
 * @param optimisticUpdateDefinitions The optimisitc updates the action causes.
 * @returns An decorated action which performs optimistic updates.
 */
function makeOptimisticUpdateMutationFn<Input, Output, CachedData>(
  actionFn: Action<Input, Output>,
  optimisticUpdateDefinitions: InternalOptimisticUpdateDefinition<
    Input,
    CachedData
  >[],
  callOptions: OperationCallOptions,
): MutationFunction<Output, Input> {
  return function performActionWithOptimisticUpdates(item) {
    const specificOptimisticUpdateDefinitions = optimisticUpdateDefinitions.map(
      (generalDefinition) =>
        getOptimisticUpdateDefinitionForSpecificItem(generalDefinition, item),
    );
    return (actionFn as InternalAction<Input, Output>).internal(
      item,
      specificOptimisticUpdateDefinitions,
      callOptions,
    );
  };
}

/**
 * Given a ReactQuery query client and our internal definition of optimistic
 * updates, this function constructs an object describing those same optimistic
 * updates in a format we can pass into React Query's useMutation hook. In other
 * words, it translates our optimistic updates definition into React Query's
 * optimistic updates definition. Check their docs for details:
 * https://tanstack.com/query/v4/docs/guides/optimistic-updates?from=reactQueryV3&original=https://react-query-v3.tanstack.com/guides/optimistic-updates
 *
 * @param queryClient The QueryClient instance used by React Query.
 * @param optimisticUpdateDefinitions A list containing internal optimistic
 * updates definition objects (i.e., a list where each object carries the
 * instructions for performing particular optimistic update).
 * @returns An object containing 'onMutate' and 'onError' functions
 * corresponding to the given optimistic update definitions (check the docs
 * linked above for details).
 */
function makeRqOptimisticUpdateOptions<ActionInput, CachedData>(
  queryClient: QueryClient,
  optimisticUpdateDefinitions: InternalOptimisticUpdateDefinition<
    ActionInput,
    CachedData
  >[],
): Pick<
  UseMutationOptions<
    unknown,
    unknown,
    ActionInput,
    OptimisticUpdateContext<CachedData>
  >,
  "onMutate" | "onError"
> {
  async function onMutate(
    item: ActionInput,
  ): Promise<OptimisticUpdateContext<CachedData>> {
    const specificOptimisticUpdateDefinitions = optimisticUpdateDefinitions.map(
      (generalDefinition) =>
        getOptimisticUpdateDefinitionForSpecificItem(generalDefinition, item),
    );

    // Cancel any outgoing refetches (so they don't overwrite our optimistic update).
    // Theoretically, we can be a bit faster. Instead of awaiting the
    // cancellation of all queries, we could cancel and update them in parallel.
    // However, awaiting cancellation hasn't yet proven to be a performance bottleneck.
    await Promise.all(
      specificOptimisticUpdateDefinitions.map(({ queryKey }) =>
        queryClient.cancelQueries(queryKey),
      ),
    );

    // We're using a Map to correctly serialize query keys that contain objects.
    const previousData: Map<QueryKey, CachedData | undefined> = new Map();
    specificOptimisticUpdateDefinitions.forEach(({ queryKey, updateQuery }) => {
      // Snapshot the currently cached value.
      const previousDataForQuery: CachedData | undefined =
        queryClient.getQueryData(queryKey);

      // Attempt to optimistically update the cache using the new value.
      try {
        queryClient.setQueryData(queryKey, updateQuery);
      } catch (error: unknown) {
        // We skip the optimistic update when `updateQuery` throws.
        reportClientError(error, { source: "optimisticUpdate" });
      }

      // Remember the snapshotted value to restore in case of an error.
      previousData.set(queryKey, previousDataForQuery);
    });

    return { previousData };
  }

  function onError(
    _err: unknown,
    _item: ActionInput,
    context: OptimisticUpdateContext<CachedData> | undefined,
  ): void {
    // All we do in case of an error is roll back all optimistic updates. We ensure
    // not to do anything else because React Query rethrows the error. This allows
    // the programmer to handle the error as they usually would (i.e., we want the
    // error handling to work as it would if the programmer wasn't using optimistic
    // updates).
    context?.previousData.forEach(async (data, queryKey) => {
      await queryClient.cancelQueries(queryKey);
      queryClient.setQueryData(queryKey, data);
    });
  }

  return {
    onMutate,
    onError,
  };
}

/**
 * Constructs the definition for optimistically updating a specific item. It
 * uses a closure over the updated item to construct an item-specific query key
 * (e.g., useful when the query key depends on an ID).
 *
 * @param optimisticUpdateDefinition The general, "uninstantiated" optimistic
 * update definition with a function for constructing the query key.
 * @param item The item triggering the Action/optimistic update (i.e., the
 * argument passed to the Action).
 * @returns A specific optimistic update definition which corresponds to the
 * provided definition and closes over the provided item.
 */
function getOptimisticUpdateDefinitionForSpecificItem<ActionInput, CachedData>(
  optimisticUpdateDefinition: InternalOptimisticUpdateDefinition<
    ActionInput,
    CachedData
  >,
  item: ActionInput,
): SpecificOptimisticUpdateDefinition<CachedData> {
  const { getQueryKey, updateQuery } = optimisticUpdateDefinition;
  return {
    queryKey: getQueryKey(item),
    updateQuery: (old) => updateQuery(item, old),
  };
}

// todo: Address the duplication between this function and the one in
// queries/core.ts. Details here: https://github.com/wasp-lang/wasp/issues/2017
/**
 * Translates a Wasp query specifier to a query cache key used by React Query.
 *
 * @param querySpecifier A query specifier that's a part of the public API:
 * https://wasp.sh/docs/features/data/operations/actions#the-useaction-hook-and-optimistic-updates
 * @returns A cache key React Query internally uses for addressing queries.
 */
function getRqQueryKeyFromSpecifier(
  querySpecifier: QuerySpecifier<unknown, unknown>,
): QueryKey {
  const [queryFn, ...otherKeys] = querySpecifier;
  return [...(queryFn as any).queryCacheKey, ...otherKeys];
}
