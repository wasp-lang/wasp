import { AuthUser } from "wasp/auth";
import { getMe } from "wasp/client/auth";
import {
  boolToStringAuth,
  boolToStringNoAuth,
  boolToVoidAuth,
  boolToVoidNoAuth,
  getAnyAuth,
  getAnyNoAuth,
  getAnyToNumberSpecified,
  getAnythingAuth,
  getAnythingNoAuth,
  getDate,
  getSerializedObjects,
  getTrueVoid,
  jsActionWithArgs,
  taskToTaskSatisfies,
  taskToTaskSpecified,
  taskToTaskUnspecified,
  unspecifiedToNumber,
  voidToStringAuth,
  voidToStringNoAuth,
} from "wasp/client/operations";

import {
  taskToTaskSatisfies as taskToTaskSatisfiesDefinition,
  taskToTaskUnspecified as taskToTaskUnspecifiedDefinition,
} from "./definitions";

import { SERIALIZABLE_OBJECTS_FIXTURE } from "./fixtures";

import {
  OperationCallOptions,
  QueryMetadata,
  useAction,
} from "wasp/client/operations";
import { Task } from "wasp/entities";
import { Payload } from "wasp/serialization";
import { Equal, Expect } from "../helpers";

type TestCases = [
  Expect<
    Equal<
      typeof taskToTaskSpecified,
      (args: Task, options?: OperationCallOptions) => Promise<Task>
    >
  >,
  Expect<
    Equal<
      typeof taskToTaskUnspecified,
      (
        args: Task,
        options?: OperationCallOptions,
      ) => ReturnType<typeof taskToTaskUnspecifiedDefinition>
    >
  >,
  Expect<
    Equal<
      typeof taskToTaskSatisfies,
      (
        args: Task,
        options?: OperationCallOptions,
      ) => ReturnType<typeof taskToTaskSatisfiesDefinition>
    >
  >,
  Expect<
    Equal<
      typeof unspecifiedToNumber,
      (args?: unknown, options?: OperationCallOptions) => Promise<number>
    >
  >,
  Expect<Equal<typeof voidToStringNoAuth, VoidClientOperation<string>>>,
  Expect<
    Equal<
      typeof boolToStringNoAuth,
      (payload: boolean, options?: OperationCallOptions) => Promise<string>
    >
  >,
  Expect<Equal<typeof voidToStringAuth, VoidClientOperation<string>>>,
  Expect<
    Equal<
      typeof boolToStringAuth,
      (payload: boolean, options?: OperationCallOptions) => Promise<string>
    >
  >,
  Expect<
    Equal<
      typeof boolToVoidNoAuth,
      (payload: boolean, options?: OperationCallOptions) => Promise<void>
    >
  >,
  Expect<
    Equal<
      typeof boolToVoidAuth,
      (payload: boolean, options?: OperationCallOptions) => Promise<void>
    >
  >,
  Expect<Equal<typeof getDate, QueryMetadata & VoidClientOperation<Date>>>,
  Expect<
    Equal<
      typeof getSerializedObjects,
      QueryMetadata & VoidClientOperation<typeof SERIALIZABLE_OBJECTS_FIXTURE>
    >
  >,
  Expect<
    Equal<
      typeof getAnythingAuth,
      QueryMetadata &
        ((args?: unknown, options?: OperationCallOptions) => Promise<Payload>)
    >
  >,
  Expect<
    Equal<
      typeof getAnythingNoAuth,
      QueryMetadata &
        ((args?: unknown, options?: OperationCallOptions) => Promise<Payload>)
    >
  >,
  Expect<
    Equal<typeof getTrueVoid, QueryMetadata & VoidClientOperation<string>>
  >,
  Expect<
    Equal<
      typeof getAnyNoAuth,
      QueryMetadata &
        ((args?: any, options?: OperationCallOptions) => Promise<any>)
    >
  >,
  Expect<
    Equal<
      typeof getAnyAuth,
      QueryMetadata &
        ((args?: any, options?: OperationCallOptions) => Promise<any>)
    >
  >,
  Expect<
    Equal<
      typeof getAnyToNumberSpecified,
      QueryMetadata &
        ((args?: any, options?: OperationCallOptions) => Promise<number>)
    >
  >,
  Expect<
    Equal<typeof getMe, QueryMetadata & VoidClientOperation<AuthUser | null>>
  >,
  Expect<
    Equal<
      typeof jsActionWithArgs,
      (args?: any, options?: OperationCallOptions) => Promise<void>
    >
  >,
];

type VoidClientOperation<Output> = (
  args?: void,
  options?: OperationCallOptions,
) => Promise<Output>;

// Never called, it only needs to type-check.
export function testOperationCallOptions(task: Task) {
  voidToStringNoAuth();
  voidToStringNoAuth(undefined, { timeout: 1000 });
  boolToStringAuth(true, { timeout: false });
  taskToTaskSpecified(task, { timeout: 1000 });
  unspecifiedToNumber(undefined, { timeout: 1000 });
  getAnyAuth({ anything: true }, { timeout: 1000 });
  getMe(undefined, { timeout: 1000 });

  // @ts-expect-error The timeout must be a number or `false`.
  voidToStringNoAuth(undefined, { timeout: "1s" });
  // @ts-expect-error Operations with input still need the input first.
  taskToTaskSpecified({ timeout: 1000 });
}

// Never called, it only needs to type-check.
export function useActionTimeoutTypeTests(task: Task) {
  const voidAction = useAction(voidToStringAuth, { timeout: 1000 });
  const boolAction = useAction(boolToStringAuth, { timeout: false });
  const taskAction = useAction(taskToTaskSpecified, {
    timeout: 1000,
    optimisticUpdates: [
      {
        getQuerySpecifier: () => [getDate],
        updateQuery: (_item, oldData) => oldData,
      },
    ],
  });

  type _TestCases = [
    Expect<Equal<typeof voidAction, () => Promise<string>>>,
    Expect<Equal<typeof boolAction, (args: boolean) => Promise<string>>>,
    Expect<Equal<typeof taskAction, (args: Task) => Promise<Task>>>,
  ];

  // @ts-expect-error The timeout must be a number or `false`.
  useAction(voidToStringAuth, { timeout: "1s" });
  // @ts-expect-error The function `useAction` returns doesn't take call options.
  taskAction(task, { timeout: 1000 });
}
