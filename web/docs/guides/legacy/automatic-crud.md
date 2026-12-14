---
title: Migrating away from Automatic CRUD
description: Wasp 0.27 removed Automatic CRUD. Replace each CRUD operation with a regular Query or Action.
sidebar_label: "Automatic CRUD"
comments: true
---

import LastCheckedWithVersionsNotice from "@site/src/components/LastCheckedWithVersionsNotice";

# Migrating away from Automatic CRUD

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

If you used the default implementations, replace them with the operations below, written for a `Task` entity that belongs to a `User`. Adjust them to your entities. Leave out the `context.user` check, and the filters that use it, in operations you marked with `isPublic`.

These operations are stricter than the defaults. They only touch the logged-in user's tasks, and `createTask` and `updateTask` write only the fields they pick from the arguments. The defaults passed the client's arguments straight to Prisma, which let clients write nested relations, including Wasp's auth tables (see the [security advisory](https://github.com/wasp-lang/wasp/security/advisories/GHSA-jrgr-h4w3-5jx5)).

```ts title="src/tasks.ts"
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
  return context.entities.Task.findMany({
    where: { user: { id: context.user.id } },
  });
};

// get
export const getTask: GetTask<Pick<Task, "id">, Task | null> = async (
  args,
  context,
) => {
  if (!context.user) {
    throw new HttpError(401);
  }
  return context.entities.Task.findUnique({
    where: { id: args.id, user: { id: context.user.id } },
  });
};

// create
type CreateTaskInput = Pick<Task, "description" | "isDone">;

export const createTask: CreateTask<CreateTaskInput, Task> = async (
  args,
  context,
) => {
  if (!context.user) {
    throw new HttpError(401);
  }
  return context.entities.Task.create({
    data: {
      description: args.description,
      isDone: args.isDone,
      user: { connect: { id: context.user.id } },
    },
  });
};

// update
type UpdateTaskInput = Pick<Task, "id"> & Partial<CreateTaskInput>;

export const updateTask: UpdateTask<UpdateTaskInput, Task> = async (
  args,
  context,
) => {
  if (!context.user) {
    throw new HttpError(401);
  }
  return context.entities.Task.update({
    where: { id: args.id, user: { id: context.user.id } },
    data: { description: args.description, isDone: args.isDone },
  });
};

// delete
export const deleteTask: DeleteTask<Pick<Task, "id">, Task> = async (
  args,
  context,
) => {
  if (!context.user) {
    throw new HttpError(401);
  }
  return context.entities.Task.delete({
    where: { id: args.id, user: { id: context.user.id } },
  });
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

[Call an Action directly](../../features/data/operations/actions.md#using-actions-on-the-client) wherever you called its old `action` method or used its old `useAction` method without options. If you passed options to `useAction`, pass the Action and the options to the [`useAction` hook](../../features/data/operations/actions.md#the-useaction-hook-and-optimistic-updates) instead:

<Tabs sideBySide>
  <TabItem value="before" label="Before">
    ```tsx title="src/TaskItem.tsx"
    import { Tasks } from "wasp/client/crud";
    import type { Task } from "wasp/entities";

    export function TaskItem({ task }: { task: Task }) {
      const updateTaskOptimistically = Tasks.update.useAction({
        optimisticUpdates: [
          {
            getQuerySpecifier: () => [Tasks.getAll.query],
            updateQuery: ({ id, isDone }, oldTasks: Task[] = []) =>
              oldTasks.map((oldTask) =>
                oldTask.id === id ? { ...oldTask, isDone } : oldTask,
              ),
          },
        ],
      });

      return (
        <li>
          <input
            type="checkbox"
            checked={task.isDone}
            onChange={(event) =>
              updateTaskOptimistically({
                id: task.id,
                isDone: event.target.checked,
              })
            }
          />
          {task.description}
          <button onClick={() => Tasks.delete.action({ id: task.id })}>
            Delete
          </button>
        </li>
      );
    }
    ```
  </TabItem>
  <TabItem value="after" label="After">
    ```tsx title="src/TaskItem.tsx"
    // highlight-start
    import {
      deleteTask,
      getTasks,
      updateTask,
      useAction,
    } from "wasp/client/operations";
    // highlight-end
    import type { Task } from "wasp/entities";

    export function TaskItem({ task }: { task: Task }) {
      // highlight-next-line
      const updateTaskOptimistically = useAction(updateTask, {
        optimisticUpdates: [
          {
            // highlight-next-line
            getQuerySpecifier: () => [getTasks],
            updateQuery: ({ id, isDone }, oldTasks: Task[] = []) =>
              oldTasks.map((oldTask) =>
                oldTask.id === id ? { ...oldTask, isDone } : oldTask,
              ),
          },
        ],
      });

      return (
        <li>
          <input
            type="checkbox"
            checked={task.isDone}
            onChange={(event) =>
              updateTaskOptimistically({
                id: task.id,
                isDone: event.target.checked,
              })
            }
          />
          {task.description}
          {/* highlight-next-line */}
          <button onClick={() => deleteTask({ id: task.id })}>Delete</button>
        </li>
      );
    }
    ```
  </TabItem>
</Tabs>

To call the operations anywhere else, including on the server, see [Using Queries](../../features/data/operations/queries.md#using-queries) and [Using Actions](../../features/data/operations/actions.md#using-actions).
