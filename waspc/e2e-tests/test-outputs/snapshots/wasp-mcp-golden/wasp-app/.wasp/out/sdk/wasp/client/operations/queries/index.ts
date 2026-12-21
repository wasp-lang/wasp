import type { QueryFor } from '@wasp/lib-client'
import { createQuery } from "./core";
import type {
  RegisteredGetTasks,
} from "../../../server/operations/queries/index";

// PUBLIC API
export const getTasks: QueryFor<RegisteredGetTasks> = createQuery<RegisteredGetTasks>(
  "/api/operations/get-tasks",
  ["Task"],
)
