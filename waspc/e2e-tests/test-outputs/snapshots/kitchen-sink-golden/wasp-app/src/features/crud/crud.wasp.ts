import { crud, page, route, type Spec } from "@wasp.sh/spec";

import { crudCreateTask, crudGetAllTasks } from "./crud" with { type: "ref" };
import { DetailPage } from "./pages/DetailPage" with { type: "ref" };
import { ListPage } from "./pages/ListPage" with { type: "ref" };

export const crudSpec: Spec = [
  crud("tasks", "Task", {
    get: {},
    getAll: {
      overrideFn: crudGetAllTasks,
    },
    create: {
      overrideFn: crudCreateTask,
    },
    update: {},
    delete: {},
  }),
  // Intentionally partial: only `getAll` is declared. Covers the case where the
  // generated CRUD must not mention the operations the user didn't ask for.
  crud("taskVotes", "TaskVote", {
    getAll: {},
  }),
  // Only the default `create` is declared, so that the e2e tests can cover it.
  crud("taskVoteCreation", "TaskVote", {
    create: {},
  }),
  route("CrudListRoute", "/crud", page(ListPage, { authRequired: true })),
  route(
    "CrudDetailRoute",
    "/crud/:id",
    page(DetailPage, { authRequired: true }),
  ),
];
