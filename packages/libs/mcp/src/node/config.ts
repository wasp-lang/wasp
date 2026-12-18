import type { z } from "zod";
import type { ActionDescription } from "../pendingActions";
import type { ScopeDefinitions } from "../scopes";
import type { McpRateLimit } from "./rateLimit";
import type { McpStore } from "./store";

export type McpServerConfig<User = unknown> = {
  name: string;
  title?: string;
  version?: string;
  instructions: string;
  scopes: ScopeDefinitions;
  initialScopes?: string[];
  insufficientScope?: InsufficientScopeBehavior;
  whoamiTool?: boolean;
  tools: AnyMcpTool<User>[];
  urls: {
    serverUrl: string;
    frontendUrl: string;
    consentPath: string;
    confirmPath?: (actionId: string) => string;
    mcpPath?: string;
  };
  store: McpStore;
  getUser: (userId: string) => Promise<User | null>;
  describeUser?: (user: User) => Record<string, unknown>;
  secret: string;
  rateLimit?: McpRateLimit | false;
  enableElicitation?: boolean;
  allowLoopbackClients?: boolean;
  log?: (entry: McpLogEntry) => void;
};

export function defineMcpTool<
  Input extends AnyZodObject,
  Output extends z.ZodType | undefined = undefined,
  User = unknown,
>(tool: McpToolDefinition<Input, Output, User>): AnyMcpTool<User> {
  return tool as AnyMcpTool<User>;
}

export function defineMcpToolFor<User>() {
  return <
    Input extends AnyZodObject,
    Output extends z.ZodType | undefined = undefined,
  >(
    tool: McpToolDefinition<Input, Output, User>,
  ): AnyMcpTool<User> => defineMcpTool(tool);
}

export type McpToolDefinition<
  Input extends AnyZodObject = AnyZodObject,
  Output extends z.ZodType | undefined = z.ZodType | undefined,
  User = unknown,
> = {
  name: string;
  title?: string;
  scope?: string;
  insufficientScope?: InsufficientScopeBehavior;
  description: string;
  input: Input;
  output?: Output;
  readOnly?: boolean;
  idempotent?: boolean;
  openWorld?: boolean;
  destructiveHint?: boolean;
  destructive?:
    | boolean
    | {
        describe?: (
          args: z.infer<Input>,
          context: McpOperationContext<User>,
        ) => Promise<McpDescribeResult> | McpDescribeResult;
      };
  operation: McpOperation<
    never,
    Output extends z.ZodType ? z.infer<Output> : unknown,
    User
  >;
};

export type AnyMcpTool<User = unknown> = McpToolDefinition<
  AnyZodObject,
  z.ZodType | undefined,
  User
>;

export type AnyZodObject = z.ZodObject<z.ZodRawShape>;

export type McpDescribeResult = ActionDescription;

export type InsufficientScopeBehavior = "stepUp" | "hide";

export type McpOperation<Args = never, Result = unknown, User = unknown> = (
  args: Args,
  context: McpOperationContext<User>,
) => Promise<Result>;

export type McpOperationContext<User = unknown> = {
  user: User;
  mcp: McpCallContext;
};

export type McpCallContext = {
  scopes: string[];
  connection: {
    id: string;
    clientId: string;
    clientName: string;
    requireConfirmation: boolean;
  };
};

export type McpPrincipal = {
  userId: string;
  connectionId: string;
  clientId: string;
  clientName: string;
  scopes: string[];
  requireConfirmation: boolean;
};

export type McpLogEntry = {
  tool: string;
  userId: string;
  connectionId: string;
  durationMs: number;
  outcome: "ok" | "error" | "confirmation_required";
};

export type McpServerTestHooks = {
  now?: () => Date;
  fetchClientMetadata?: (url: URL) => Promise<unknown>;
  confirmation?: {
    waitMs?: number;
    pollMs?: number;
    maxWaits?: number;
  };
};
