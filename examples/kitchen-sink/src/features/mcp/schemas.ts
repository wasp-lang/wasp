import { z } from "zod";

export const GetTasksInput = z.object({});

export const CreateTaskInput = z.object({
  description: z.string().min(1),
});
