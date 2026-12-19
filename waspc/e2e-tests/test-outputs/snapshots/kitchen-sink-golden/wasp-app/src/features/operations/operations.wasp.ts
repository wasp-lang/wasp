import { action, page, query, route, type Spec } from "@wasp/spec";

import {
  CreateTaskInput,
  CreateTaskOutput,
  GetTasksInput,
} from "../mcp/schemas" with { type: "ref" };
import {
  createTask,
  deleteCompletedTasks,
  toggleAllTasks,
  updateTaskIsDone,
} from "./actions" with { type: "ref" };
import getOldestTask from "./getOldestTask" with { type: "ref" };
import { SerializationPage } from "./pages/SerializationPage" with { type: "ref" };
import { TaskDetailPage } from "./pages/TaskDetailPage" with { type: "ref" };
import { TasksPage } from "./pages/TasksPage" with { type: "ref" };
import {
  getNumTasks,
  getSerializedObjects,
  getTask,
  getTasks,
} from "./queries" with { type: "ref" };

export const operationsSpec: Spec = [
  route("TasksRoute", "/tasks", page(TasksPage, { authRequired: true })),
  route(
    "TaskRoute",
    "/tasks/:id",
    page(TaskDetailPage, { authRequired: true }),
  ),
  query(getTasks, {
    entities: ["Task"],
    expose: {
      mcp: {
        description: "Lists the user's tasks, oldest first.",
        input: GetTasksInput,
      },
    },
  }),
  query(getNumTasks, { entities: ["Task"], auth: false }),
  query(getTask, { entities: ["Task"] }),
  query(getOldestTask, { entities: ["Task"] }),
  action(createTask, {
    entities: ["Task"],
    expose: {
      mcp: {
        description: "Creates a task with the given description.",
        input: CreateTaskInput,
        output: CreateTaskOutput,
      },
    },
  }),
  action(updateTaskIsDone, { entities: ["Task"] }),
  action(deleteCompletedTasks, { entities: ["Task"] }),
  action(toggleAllTasks, { entities: ["Task"] }),
  query(getSerializedObjects),
  route("SerializationRoute", "/serialization", page(SerializationPage)),
];
