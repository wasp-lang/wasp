import type { ActionFor } from '@wasp/lib-client'
import { createAction } from "./core";
import type {
  RegisteredCustomSignup,
  RegisteredCreateTask,
  RegisteredUpdateTaskIsDone,
  RegisteredDeleteCompletedTasks,
  RegisteredToggleAllTasks,
  RegisteredSlowCall,
  RegisteredRequestUppercaseText,
  RegisteredTestingAction,
  RegisteredTaskToTaskUnspecified,
  RegisteredTaskToTaskSatisfies,
  RegisteredTaskToTaskSpecified,
  RegisteredVoidToStringAuth,
  RegisteredVoidToStringNoAuth,
  RegisteredUnspecifiedToNumber,
  RegisteredBoolToStringAuth,
  RegisteredBoolToStringNoAuth,
  RegisteredBoolToVoidNoAuth,
  RegisteredBoolToVoidAuth,
  RegisteredJsActionWithArgs,
} from "../../../server/operations/actions/index";

// PUBLIC API
export const customSignup: ActionFor<RegisteredCustomSignup> = createAction<RegisteredCustomSignup>(
  "/api/operations/custom-signup",
  [],
)

// PUBLIC API
export const createTask: ActionFor<RegisteredCreateTask> = createAction<RegisteredCreateTask>(
  "/api/operations/create-task",
  ["Task"],
)

// PUBLIC API
export const updateTaskIsDone: ActionFor<RegisteredUpdateTaskIsDone> = createAction<RegisteredUpdateTaskIsDone>(
  "/api/operations/update-task-is-done",
  ["Task"],
)

// PUBLIC API
export const deleteCompletedTasks: ActionFor<RegisteredDeleteCompletedTasks> = createAction<RegisteredDeleteCompletedTasks>(
  "/api/operations/delete-completed-tasks",
  ["Task"],
)

// PUBLIC API
export const toggleAllTasks: ActionFor<RegisteredToggleAllTasks> = createAction<RegisteredToggleAllTasks>(
  "/api/operations/toggle-all-tasks",
  ["Task"],
)

// PUBLIC API
export const slowCall: ActionFor<RegisteredSlowCall> = createAction<RegisteredSlowCall>(
  "/api/operations/slow-call",
  [],
)

// PUBLIC API
export const requestUppercaseText: ActionFor<RegisteredRequestUppercaseText> = createAction<RegisteredRequestUppercaseText>(
  "/api/operations/request-uppercase-text",
  ["UppercaseTextRequest"],
)

// PUBLIC API
export const testingAction: ActionFor<RegisteredTestingAction> = createAction<RegisteredTestingAction>(
  "/api/operations/testing-action",
  [],
)

// PUBLIC API
export const taskToTaskUnspecified: ActionFor<RegisteredTaskToTaskUnspecified> = createAction<RegisteredTaskToTaskUnspecified>(
  "/api/operations/task-to-task-unspecified",
  ["Task"],
)

// PUBLIC API
export const taskToTaskSatisfies: ActionFor<RegisteredTaskToTaskSatisfies> = createAction<RegisteredTaskToTaskSatisfies>(
  "/api/operations/task-to-task-satisfies",
  ["Task"],
)

// PUBLIC API
export const taskToTaskSpecified: ActionFor<RegisteredTaskToTaskSpecified> = createAction<RegisteredTaskToTaskSpecified>(
  "/api/operations/task-to-task-specified",
  ["Task"],
)

// PUBLIC API
export const voidToStringAuth: ActionFor<RegisteredVoidToStringAuth> = createAction<RegisteredVoidToStringAuth>(
  "/api/operations/void-to-string-auth",
  ["Task"],
)

// PUBLIC API
export const voidToStringNoAuth: ActionFor<RegisteredVoidToStringNoAuth> = createAction<RegisteredVoidToStringNoAuth>(
  "/api/operations/void-to-string-no-auth",
  ["Task"],
)

// PUBLIC API
export const unspecifiedToNumber: ActionFor<RegisteredUnspecifiedToNumber> = createAction<RegisteredUnspecifiedToNumber>(
  "/api/operations/unspecified-to-number",
  ["Task"],
)

// PUBLIC API
export const boolToStringAuth: ActionFor<RegisteredBoolToStringAuth> = createAction<RegisteredBoolToStringAuth>(
  "/api/operations/bool-to-string-auth",
  ["Task"],
)

// PUBLIC API
export const boolToStringNoAuth: ActionFor<RegisteredBoolToStringNoAuth> = createAction<RegisteredBoolToStringNoAuth>(
  "/api/operations/bool-to-string-no-auth",
  ["Task"],
)

// PUBLIC API
export const boolToVoidNoAuth: ActionFor<RegisteredBoolToVoidNoAuth> = createAction<RegisteredBoolToVoidNoAuth>(
  "/api/operations/bool-to-void-no-auth",
  ["Task"],
)

// PUBLIC API
export const boolToVoidAuth: ActionFor<RegisteredBoolToVoidAuth> = createAction<RegisteredBoolToVoidAuth>(
  "/api/operations/bool-to-void-auth",
  ["Task"],
)

// PUBLIC API
export const jsActionWithArgs: ActionFor<RegisteredJsActionWithArgs> = createAction<RegisteredJsActionWithArgs>(
  "/api/operations/js-action-with-args",
  ["Task"],
)
