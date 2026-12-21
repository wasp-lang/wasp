import type { QueryFor } from '@wasp/lib-client'
import { createQuery } from "./core";
import type {
  RegisteredGetTasks,
  RegisteredGetNumTasks,
  RegisteredGetTask,
  RegisteredGetOldestTask,
  RegisteredGetSerializedObjects,
  RegisteredGetTextUppercaseRequests,
  RegisteredGetTeapot,
  RegisteredGetDate,
  RegisteredGetAnythingNoAuth,
  RegisteredGetAnythingAuth,
  RegisteredGetTrueVoid,
  RegisteredGetAnyNoAuth,
  RegisteredGetAnyAuth,
  RegisteredGetAnyToNumberSpecified,
} from "../../../server/operations/queries/index";

// PUBLIC API
export const getTasks: QueryFor<RegisteredGetTasks> = createQuery<RegisteredGetTasks>(
  "/api/operations/get-tasks",
  ["Task"],
)

// PUBLIC API
export const getNumTasks: QueryFor<RegisteredGetNumTasks> = createQuery<RegisteredGetNumTasks>(
  "/api/operations/get-num-tasks",
  ["Task"],
)

// PUBLIC API
export const getTask: QueryFor<RegisteredGetTask> = createQuery<RegisteredGetTask>(
  "/api/operations/get-task",
  ["Task"],
)

// PUBLIC API
export const getOldestTask: QueryFor<RegisteredGetOldestTask> = createQuery<RegisteredGetOldestTask>(
  "/api/operations/get-oldest-task",
  ["Task"],
)

// PUBLIC API
export const getSerializedObjects: QueryFor<RegisteredGetSerializedObjects> = createQuery<RegisteredGetSerializedObjects>(
  "/api/operations/get-serialized-objects",
  [],
)

// PUBLIC API
export const getTextUppercaseRequests: QueryFor<RegisteredGetTextUppercaseRequests> = createQuery<RegisteredGetTextUppercaseRequests>(
  "/api/operations/get-text-uppercase-requests",
  ["UppercaseTextRequest"],
)

// PUBLIC API
export const getTeapot: QueryFor<RegisteredGetTeapot> = createQuery<RegisteredGetTeapot>(
  "/api/operations/get-teapot",
  [],
)

// PUBLIC API
export const getDate: QueryFor<RegisteredGetDate> = createQuery<RegisteredGetDate>(
  "/api/operations/get-date",
  [],
)

// PUBLIC API
export const getAnythingNoAuth: QueryFor<RegisteredGetAnythingNoAuth> = createQuery<RegisteredGetAnythingNoAuth>(
  "/api/operations/get-anything-no-auth",
  [],
)

// PUBLIC API
export const getAnythingAuth: QueryFor<RegisteredGetAnythingAuth> = createQuery<RegisteredGetAnythingAuth>(
  "/api/operations/get-anything-auth",
  [],
)

// PUBLIC API
export const getTrueVoid: QueryFor<RegisteredGetTrueVoid> = createQuery<RegisteredGetTrueVoid>(
  "/api/operations/get-true-void",
  [],
)

// PUBLIC API
export const getAnyNoAuth: QueryFor<RegisteredGetAnyNoAuth> = createQuery<RegisteredGetAnyNoAuth>(
  "/api/operations/get-any-no-auth",
  [],
)

// PUBLIC API
export const getAnyAuth: QueryFor<RegisteredGetAnyAuth> = createQuery<RegisteredGetAnyAuth>(
  "/api/operations/get-any-auth",
  [],
)

// PUBLIC API
export const getAnyToNumberSpecified: QueryFor<RegisteredGetAnyToNumberSpecified> = createQuery<RegisteredGetAnyToNumberSpecified>(
  "/api/operations/get-any-to-number-specified",
  [],
)
