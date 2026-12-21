export type ConnectionSummary = {
  clientId: string;
  clientName: string;
  clientHost: string;
  scopes: string[];
  requestedScopes: string[];
  requireConfirmation: boolean;
  createdAt: string;
  lastUsedAt: string | null;
};
