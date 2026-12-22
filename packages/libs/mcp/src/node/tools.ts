import { HttpError, type NonEmptyArray } from "@wasp/lib-sdk-core";
import { z } from "zod";
import { expandScopes } from "../scopes";
import type { AnyMcpTool, McpOperationContext, McpPrincipal } from "./config";
import { CONFIRMATION_STATUSES } from "./confirmations/state";
import type { McpRuntime, McpRuntimeBase } from "./runtime";

export async function runTool<User>(
  runtime: McpRuntime<User>,
  tool: AnyMcpTool<User>,
  args: Record<string, unknown>,
  principal: McpPrincipal,
): Promise<unknown> {
  const context = await createOperationContext(runtime, principal);
  return tool.operation(args as never, context);
}

export function serializeToolOutput(
  result: unknown,
  outputSchema: z.ZodType | undefined,
): unknown {
  const jsonValue =
    result === undefined ? null : JSON.parse(JSON.stringify(result));
  if (!outputSchema) {
    return jsonValue;
  }
  const parsed = outputSchema.safeParse(jsonValue);
  if (!parsed.success) {
    throw new Error(
      `The tool's result doesn't match its output schema: ${parsed.error.message}`,
    );
  }
  return parsed.data;
}

export async function createOperationContext<User>(
  runtime: McpRuntime<User>,
  principal: McpPrincipal,
): Promise<McpOperationContext<User>> {
  const user = await runtime.config.getUser(principal.userId);
  if (user === null) {
    throw new HttpError(401, "The connected user no longer exists.");
  }
  return {
    user,
    mcp: {
      scopes: expandScopes(runtime.scopes, principal.scopes),
      connection: {
        id: principal.connectionId,
        clientId: principal.clientId,
        clientName: principal.clientName,
        requireConfirmation: principal.requireConfirmation,
      },
    },
  };
}

export function hasScope(
  runtime: McpRuntimeBase,
  principal: McpPrincipal,
  scope: string | undefined,
): boolean {
  if (!scope) {
    return true;
  }
  return expandScopes(runtime.scopes, principal.scopes).includes(scope);
}

export function getStepUpScopes(
  runtime: McpRuntimeBase,
  principal: McpPrincipal,
  requiredScope: string,
): NonEmptyArray<string> {
  return expandScopes(runtime.scopes, [
    ...principal.scopes,
    requiredScope,
  ]) as NonEmptyArray<string>;
}

export function isDestructiveTool<User>(tool: AnyMcpTool<User>): boolean {
  return Boolean(tool.destructive);
}

export function getToolDescription<User>(tool: AnyMcpTool<User>): string {
  if (!isDestructiveTool(tool)) {
    return tool.description;
  }
  const destructiveDescriptionSuffix =
    " This changes something that can't be undone, so the user may have to approve it in the app first: clients that can open web pages show the approval page themselves, otherwise the result has status confirmation_required and a confirmUrl to share with the user. Nothing happens until they approve, after which calling this tool again with the same arguments returns the result.";
  return tool.description + destructiveDescriptionSuffix;
}

export function createDestructiveOutputSchema(
  output: z.ZodType | undefined,
): z.ZodType {
  return z.object({
    status: confirmationStatusSchema,
    result: (output ?? z.unknown())
      .optional()
      .describe("The tool's output (status completed)."),
    confirmUrl: z
      .string()
      .optional()
      .describe(
        "The page where the user approves or denies (status confirmation_required).",
      ),
    actionId: z.string().optional().describe("The pending action's ID."),
    expiresAt: z
      .string()
      .optional()
      .describe("When the confirmation expires (ISO 8601)."),
    message: z.string().optional().describe("What to tell the user."),
  });
}

const confirmationStatusSchema = z
  .enum(CONFIRMATION_STATUSES)
  .describe(
    "completed: the tool ran, its output is in `result`. confirmation_required: nothing happened yet, share `confirmUrl` with the user, the tool runs once they approve. denied: the user said no. expired: the user didn't decide in time.",
  );
