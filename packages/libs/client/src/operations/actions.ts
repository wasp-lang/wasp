import type {
  GenericBackendOperation,
  OperationRpcFor,
} from "@wasp/lib-sdk-core";

export type ActionFor<BackendAction extends GenericBackendOperation> =
  OperationRpcFor<BackendAction>;
