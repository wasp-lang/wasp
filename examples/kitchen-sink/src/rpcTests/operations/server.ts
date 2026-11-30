import {
  boolToStringAuth,
  boolToStringNoAuth,
  boolToVoidAuth,
  boolToVoidNoAuth,
  getAnyAuth,
  getAnyNoAuth,
  getAnythingAuth,
  getAnythingNoAuth,
  getAnyToNumberSpecified,
  getTrueVoid,
  jsActionWithArgs,
  taskToTaskSatisfies,
  taskToTaskSpecified,
  taskToTaskUnspecified,
  unspecifiedToNumber,
  voidToStringAuth,
  voidToStringNoAuth,
  type TestingAction,
} from "wasp/server/operations";

import {
  taskToTaskSatisfies as taskToTaskSatisfiesDefinition,
  taskToTaskUnspecified as taskToTaskUnspecifiedDefinition,
} from "./definitions";

import { AuthUser } from "wasp/auth";
import { Task } from "wasp/entities";
import { Payload } from "wasp/serialization";
import { Equal, Expect } from "../helpers";

export const testingAction: TestingAction = async (_args, context) => {
  // TODO: (Filip) When sorting out the tests, we should also test whether the
  // outputs are correct. See:
  // - https://github.com/wasp-lang/wasp/issues/2024
  // - https://github.com/wasp-lang/wasp/issues/2011
  await voidToStringNoAuth();
  await boolToStringNoAuth(true);

  const user = context.user;
  if (!user) {
    return;
  }

  await voidToStringAuth({ user });
  await boolToStringAuth(true, { user });

  await boolToVoidNoAuth(true);
  await boolToVoidAuth(true, { user });

  // Forwards the caller's signal to the called operation.
  await boolToVoidAuth(true, { user, signal: context.signal });
};

type AuthenticatedContext = { user: AuthUser; signal?: AbortSignal };

type TestCases = [
  Expect<
    Equal<
      typeof taskToTaskUnspecified,
      (
        args: Task,
        ctx: AuthenticatedContext,
      ) => ReturnType<typeof taskToTaskUnspecifiedDefinition>
    >
  >,
  Expect<
    Equal<
      typeof taskToTaskSatisfies,
      (
        args: Task,
        ctx: AuthenticatedContext,
      ) => ReturnType<typeof taskToTaskSatisfiesDefinition>
    >
  >,
  Expect<
    Equal<
      typeof taskToTaskSpecified,
      (args: Task, ctx: AuthenticatedContext) => Promise<Task>
    >
  >,
  Expect<
    Equal<
      typeof unspecifiedToNumber,
      (args: unknown, ctx: AuthenticatedContext) => Promise<number>
    >
  >,
  Expect<Equal<typeof voidToStringNoAuth, () => Promise<string>>>,
  Expect<
    Equal<typeof boolToStringNoAuth, (payload: boolean) => Promise<string>>
  >,
  Expect<
    Equal<
      typeof voidToStringAuth,
      (ctx: AuthenticatedContext) => Promise<string>
    >
  >,
  Expect<
    Equal<
      typeof boolToStringAuth,
      (payload: boolean, ctx: AuthenticatedContext) => Promise<string>
    >
  >,
  Expect<Equal<typeof boolToVoidNoAuth, (payload: boolean) => Promise<void>>>,
  Expect<
    Equal<
      typeof boolToVoidAuth,
      (payload: boolean, ctx: AuthenticatedContext) => Promise<void>
    >
  >,
  Expect<
    Equal<
      typeof getAnythingAuth,
      (args: unknown, ctx: AuthenticatedContext) => Promise<Payload>
    >
  >,
  Expect<Equal<typeof getAnythingNoAuth, (args?: unknown) => Promise<Payload>>>,
  Expect<
    Equal<typeof getTrueVoid, (ctx: AuthenticatedContext) => Promise<string>>
  >,
  Expect<Equal<typeof getAnyNoAuth, (args?: any) => Promise<any>>>,
  Expect<
    Equal<
      typeof getAnyAuth,
      (args: any, ctx: AuthenticatedContext) => Promise<any>
    >
  >,
  Expect<
    Equal<
      typeof getAnyToNumberSpecified,
      (args: any, ctx: AuthenticatedContext) => Promise<number>
    >
  >,
  // TODO: update this test to include a function that destructures
  // the `args` object. This currently fails with functions imported
  // from JavaScript files.
  Expect<
    Equal<
      typeof jsActionWithArgs,
      (args: any, ctx: AuthenticatedContext) => Promise<void>
    >
  >,
];
