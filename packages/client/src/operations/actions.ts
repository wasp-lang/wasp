import type { GenericBackendOperation, OperationRpcFor } from "@wasp/sdk-core";

export type ActionFor<BackendAction extends GenericBackendOperation> =
  OperationRpcFor<BackendAction>;
