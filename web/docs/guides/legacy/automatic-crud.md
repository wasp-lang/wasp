---
title: Migrating from Automatic CRUD in 0.27
description: Wasp 0.27 removed Automatic CRUD. Replace each CRUD operation with a regular Query or Action.
sidebar_label: "Automatic CRUD"
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Migrating from Automatic CRUD

<LastCheckedWithVersionsNotice versions={{ Wasp: "0.27" }} />

Automatic CRUD generated Queries and Actions for an entity. We introduced it as an early preview in Wasp 0.11, and it stayed in preview for over three years. In that time, we haven't found a case where it was more useful than writing regular [Queries](../../features/data/operations/queries.md) and [Actions](../../features/data/operations/actions.md), so we removed it in Wasp 0.27.

## Declare the operations

Declare each CRUD operation you used as a regular [Query](../../features/data/operations/queries.md) or [Action](../../features/data/operations/actions.md):

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="main.wasp.ts"
    import { app, crud } from "@wasp/spec";
    import { createTask } from "./src/tasks" with { type: "ref" };

    export default app({
      // ...
      spec: [
        crud("Tasks", "Task", {
          getAll: { isPublic: true },
          get: {},
          create: { overrideFn: createTask },
          update: {},
          delete: {},
        }),
      ],
    });
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="main.wasp.ts"
    // highlight-start
    import { action, app, query } from "@wasp/spec";
    import {
      createTask,
      deleteTask,
      getTask,
      getTasks,
      updateTask,
    } from "./src/tasks" with { type: "ref" };
    // highlight-end

    export default app({
      // ...
      spec: [
        // highlight-start
        query(getTasks, { entities: ["Task"] }),
        query(getTask, { entities: ["Task"] }),
        action(createTask, { entities: ["Task"] }),
        action(updateTask, { entities: ["Task"] }),
        action(deleteTask, { entities: ["Task"] }),
        // highlight-end
      ],
    });
    ```
  </TabItem>
</Tabs>

## Default CRUD implementations

If you used the default implementations, the examples below show each of them for a `Task` entity. Adjust them to your entities. Leave out the `context.user` check in operations you marked with `isPublic`.

```ts title="src/tasks.ts"
import type { Prisma } from "@prisma/client";
import type { Task } from "wasp/entities";
import { HttpError } from "wasp/errors";
import type {
  CreateTask,
  DeleteTask,
  GetTask,
  GetTasks,
  UpdateTask,
} from "wasp/server/operations";

// getAll
export const getTasks: GetTasks<void, Task[]> = async (_args, context) => {
  if (!context.user) {
    throw new HttpError(401);
  }
  return context.entities.Task.findMany();
};

// get
export const getTask: GetTask<Pick<Task, "id">, Task | null> = async (
  args,
  context,
) => {
  if (!context.user) {
    throw new HttpError(401);
  }
  return context.entities.Task.findUnique({ where: { id: args.id } });
};

// create
export const createTask: CreateTask<Prisma.TaskCreateManyInput, Task> = async (
  args,
  context,
) => {
  if (!context.user) {
    throw new HttpError(401);
  }
  return context.entities.Task.create({ data: args });
};

// update
export const updateTask: UpdateTask<
  Pick<Task, "id"> & Prisma.TaskUncheckedUpdateManyInput,
  Task
> = async (args, context) => {
  if (!context.user) {
    throw new HttpError(401);
  }
  const { id, ...data } = args;
  return context.entities.Task.update({ where: { id }, data });
};

// delete
export const deleteTask: DeleteTask<Pick<Task, "id">, Task> = async (
  args,
  context,
) => {
  if (!context.user) {
    throw new HttpError(401);
  }
  return context.entities.Task.delete({ where: { id: args.id } });
};
```

## Custom CRUD implementations

If you overrode an operation with `overrideFn`, keep its implementation and change only its type:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```ts title="src/tasks.ts"
    import type { Task } from "wasp/entities";
    import type { Tasks } from "wasp/server/crud";

    type CreateTaskInput = Pick<Task, "description">;

    export const createTask: Tasks.CreateAction<CreateTaskInput, Task> = async (
      args,
      context,
    ) => {
      // ...
    };
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```ts title="src/tasks.ts"
    import type { Task } from "wasp/entities";
    // highlight-next-line
    import type { CreateTask } from "wasp/server/operations";

    type CreateTaskInput = Pick<Task, "description">;

    // highlight-next-line
    export const createTask: CreateTask<CreateTaskInput, Task> = async (
      args,
      context,
    ) => {
      // ...
    };
    ```
  </TabItem>
</Tabs>

## CRUD on the client

Import the operations from `wasp/client/operations` instead of the CRUD object from `wasp/client/crud`.

### Queries

Pass the Query to the [`useQuery` hook](../../features/data/operations/queries.md#using-queries-on-the-client), followed by the arguments you passed to the old `useQuery` method:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```tsx title="src/TaskPage.tsx"
    import { Tasks } from "wasp/client/crud";

    export function TaskPage({ taskId }: { taskId: number }) {
      const { data: tasks } = Tasks.getAll.useQuery();
      const { data: task } = Tasks.get.useQuery({ id: taskId });

      // ...
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```tsx title="src/TaskPage.tsx"
    // highlight-next-line
    import { getTask, getTasks, useQuery } from "wasp/client/operations";

    export function TaskPage({ taskId }: { taskId: number }) {
      // highlight-start
      const { data: tasks } = useQuery(getTasks);
      const { data: task } = useQuery(getTask, { id: taskId });
      // highlight-end

      // ...
    }
    ```
  </TabItem>
</Tabs>

### Actions

[Call the Actions directly](../../features/data/operations/actions.md#using-actions-on-the-client), so you don't need the old `useAction` method:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```tsx title="src/TaskItem.tsx"
    import { Tasks } from "wasp/client/crud";
    import type { Task } from "wasp/entities";

    export function TaskItem({ task }: { task: Task }) {
      const updateTask = Tasks.update.useAction();
      const deleteTask = Tasks.delete.useAction();

      return (
        <li>
          <input
            type="checkbox"
            checked={task.isDone}
            onChange={(event) =>
              updateTask({ id: task.id, isDone: event.target.checked })
            }
          />
          {task.description}
          <button onClick={() => deleteTask({ id: task.id })}>Delete</button>
        </li>
      );
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```tsx title="src/TaskItem.tsx"
    // highlight-next-line
    import { deleteTask, updateTask } from "wasp/client/operations";
    import type { Task } from "wasp/entities";

    export function TaskItem({ task }: { task: Task }) {
      return (
        <li>
          <input
            type="checkbox"
            checked={task.isDone}
            onChange={(event) =>
              updateTask({ id: task.id, isDone: event.target.checked })
            }
          />
          {task.description}
          <button onClick={() => deleteTask({ id: task.id })}>Delete</button>
        </li>
      );
    }
    ```
  </TabItem>
</Tabs>

If you passed options to the old `useAction` method, pass them to the [`useAction` hook](../../features/data/operations/actions.md#the-useaction-hook-and-optimistic-updates) instead, like `useAction(updateTask, options)`.

Outside of React components, call the operations directly. For example, `Tasks.getAll.query()` becomes `getTasks()`, and `Tasks.create.action(args)` becomes `createTask(args)`.
