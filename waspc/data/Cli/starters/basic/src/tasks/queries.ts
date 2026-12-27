import { HttpError } from "wasp/errors";
import { type GetTasks } from "wasp/server/operations";

export const getTasks = (async (_args, context) => {
  if (!context.user) {
    throw new HttpError(401);
  }

  return context.entities.Task.findMany({
    where: { user: { id: context.user.id } },
    orderBy: { createdAt: "desc" },
    include: {
      tags: {
        orderBy: { name: "asc" },
      },
    },
  });
}) satisfies GetTasks<void>;

export type TaskWithTags = Awaited<ReturnType<typeof getTasks>>[number];
