---
title: "Prisma schema file: define your data model in Wasp"
sidebar_label: Prisma schema file
description: Wasp uses Prisma to interact with the database, and you can define your Wasp data model in the schema.prisma file.
---

import { ImgWithCaption } from '@site/blog/components/ImgWithCaption'

# Prisma schema file

Wasp uses [Prisma](https://www.prisma.io/) to interact with the database. Prisma is a "Next-generation Node.js and TypeScript ORM" that provides a type-safe API for working with your database.

With Prisma, you define your application's data model in a `schema.prisma` file. Read more about how Wasp Entities relate to Prisma models on the [Entities](./entities.md) page.

In Wasp, the `schema.prisma` file is located in your project's root directory:

```c
.
├── main.wasp.ts
...
├── package.json
├── public
// highlight-next-line
├── schema.prisma
├── src
├── tsconfig.json
├── tsconfig.src.json
├── tsconfig.wasp.json
└── vite.config.ts
```

Wasp uses the `schema.prisma` file to understand your app's data model and generate the necessary code to interact with the database.

## Wasp file and Prisma schema file

Let's see how Wasp and Prisma files work together to define your application.

Here's an example `schema.prisma` file where we defined some database options and two models (User and Task) with a one-to-many relationship:

```prisma title="schema.prisma"
datasource db {
  provider = "postgresql"
  url      = env("DATABASE_URL")
}

generator client {
  provider = "prisma-client-js"
}

model User {
  id      Int        @id @default(autoincrement())
  tasks   Task[]
}

model Task {
  id          Int        @id @default(autoincrement())
  description String
  isDone      Boolean    @default(false)
  user        User       @relation(fields: [userId], references: [id])
  userId      Int
}
```

Wasp reads this `schema.prisma` file and extracts the info about your database models and database config.

The `datasource` block defines which database you want to use (PostgreSQL in this case) and some other options.

The `generator` block defines how to generate the Prisma Client code that you can use in your application to interact with the database.

<ImgWithCaption alt="Relationship between Wasp file and Prisma file" source="img/docs/features/data/prisma-file/prisma_in_wasp_spec.png" caption="Relationship between Wasp file and Prisma file" width="500px" />

Finally, Prisma models become Wasp Entities which can be then used in the `main.wasp.ts` file:

```ts title="main.wasp.ts"
import { api, app, job, query } from "@wasp/spec";
import { fooBar } from "./src/apis" with { type: "ref" };
import { getTasks } from "./src/queries" with { type: "ref" };
import { foo } from "./src/workers/bar" with { type: "ref" };

export default app({
  // ...
  spec: [
    // Using Wasp Entities in the Wasp file.
    // highlight-next-line
    query(getTasks, { entities: ["Task"] }),
    job(foo, {
      executor: "PgBoss",
      // highlight-next-line
      entities: ["Task"],
    }),
    api("GET", "/foo/bar/:email", fooBar, {
      // highlight-next-line
      entities: ["Task"],
    }),
  ],
});
```

In the implementation of the `getTasks` query, `Task` is a Wasp Entity that corresponds to the `Task` model defined in the `schema.prisma` file.

The same goes for the `foo` job and `fooBar` API, where `Task` is used as an Entity.

To learn more about the relationship between Wasp Entities and Prisma models, check out the [Entities](./entities.md) page.

## Wasp-specific Prisma configuration

Wasp mostly lets you use the Prisma schema file as you would in any other JS/TS project. However, there are some Wasp-specific rules you need to follow.

### The `datasource` block

```prisma title="schema.prisma"
datasource db {
  provider = "postgresql"
  url      = env("DATABASE_URL")
}
```

Wasp takes the `datasource` you write and uses it as-is.

There are some rules you need to follow:

- You can only use `"postgresql"` or `"sqlite"` as the `provider` because Wasp only supports PostgreSQL and SQLite databases for now.
- You must set the `url` field to `env("DATABASE_URL")` so that Wasp can work properly with your database.

### The `generator` blocks

```prisma title="schema.prisma"
generator client {
  provider = "prisma-client-js"
}
```

Wasp requires that there is a `generator` block with `provider = "prisma-client-js"` in the `schema.prisma` file.

You can add additional generators if you need them in your project.

### The `model` blocks

```prisma title="schema.prisma"
model User {
  id      Int        @id @default(autoincrement())
  tasks   Task[]
}

model Task {
  id          Int        @id @default(autoincrement())
  description String
  isDone      Boolean    @default(false)
  user        User       @relation(fields: [userId], references: [id])
  userId      Int
}
```

You can define your models in any way you like, if it's valid Prisma schema code, it will work with Wasp.

### The `enum` blocks

As our applications grow in complexity, we might want to use [Prisma `enum`s](https://www.prisma.io/docs/orm/v6/prisma-schema/data-model/models#defining-enums) to closely define our app's domain. For example, if we had a `Task` model with a boolean `isDone`, and we wanted to start to track whether it is in progress, we could migrate the field to a more expressive type:

```prisma title="schema.prisma"
enum TaskStatus {
  NotStarted
  Doing
  Done
}

model Task {
  ...
  state TaskStatus @default(NotStarted)
}
```

Make sure to check [Prisma's enum compatibility with your database](https://www.prisma.io/docs/orm/v6/reference/database-features#misc).
If it works with Prisma, it will work with Wasp.

#### How to use `enum`s in your code

If you need to access your `enum` cases and their values from your server, you can import them directly from `@prisma/client`:

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js title="src/queries.js"
    import { TaskStatus } from "@prisma/client";

    export const getTasks = async (args, context) => {
      return context.entities.Task.findMany({
        orderBy: { id: "asc" },
        where: { NOT: { state: TaskStatus.Done } },
      });
    };
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts title="src/queries.ts"
    import { TaskStatus } from "@prisma/client";
    import { type Task } from "wasp/entities";
    import { type GetTasks } from "wasp/server/operations";

    export const getTasks: GetTasks<void, Task[]> = async (args, context) => {
      return context.entities.Task.findMany({
        orderBy: { id: "asc" },
        where: { NOT: { state: TaskStatus.Done } },
      });
    };
    ```
  </TabItem>
</Tabs>

You can also access them from your client code:

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js title="src/views/TaskList.jsx"
    import { TaskStatus } from "@prisma/client";

    const TaskRow = ({ task }) => {
      return (
        <div>
          <input
            type="checkbox"
            id={String(task.id)}
            checked={task.state === TaskStatus.Done}
          />
          {task.description}
        </div>
      );
    };
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts title="src/views/TaskList.tsx"
    import { TaskStatus } from "@prisma/client";
    import { type Task } from "wasp/entities";

    const TaskRow = ({ task }: { task: Task }) => {
      return (
        <div>
          <input
            type="checkbox"
            id={String(task.id)}
            checked={task.state === TaskStatus.Done}
          />
          {task.description}
        </div>
      );
    };
    ```
  </TabItem>
</Tabs>

:::note Triple slash comments
Wasp only supports `///` in the _leading_ position:

```prisma title="schema.prisma"
model User {
  // highlight-next-line
  /// The unique identifier for the user.
  id Int @id @default(autoincrement())
}
```

However, Wasp does not support `///` comments in the _trailing_ position:

```prisma title="schema.prisma"
model User {
  // highlight-next-line
  id Int @id @default(autoincrement()) /// This is not supported
}
```

We are aware of this issue and are tracking it at [#3041](https://github.com/wasp-lang/wasp/issues/3041), let us know if this is something you need.
:::

## Prisma preview features

Prisma is still in active development and some of its features are not yet stable. To enable various preview features in Prisma, you need to add the `previewFeatures` field to the `generator` block in the `schema.prisma` file.

For example, this is how you enable the `relationJoins` preview feature, which lets Prisma load relations with database joins:

```prisma title="schema.prisma"
generator client {
  provider        = "prisma-client-js"
  previewFeatures = ["relationJoins"]
}

// ...
```

Read more about [Prisma preview features](https://www.prisma.io/docs/orm/v6/reference/preview-features/client-preview-features).

## PostgreSQL extensions

To use a PostgreSQL extension like `pgvector` or `pg_trgm`, install it with a custom migration:

1. Create an empty migration:

   ```shell auto-cli
   wasp db migrate-dev --create-only --name add-pgvector
   ```

2. Add the SQL that installs the extension to the new `migration.sql` file:

   ```sql title="migrations/<timestamp>_add_pgvector/migration.sql"
   CREATE EXTENSION IF NOT EXISTS vector;
   ```

3. Apply the migration:

   ```shell auto-cli
   wasp db migrate-dev
   ```

Your database server must have the extension available. In development, you can [use a custom Docker image](./databases.md#custom-database) that includes it.

Read more about [using PostgreSQL extensions in Prisma](https://www.prisma.io/docs/orm/v6/prisma-schema/postgresql-extensions).
