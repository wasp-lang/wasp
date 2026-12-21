export type ConnectionSummary = {
  clientId: string;
  clientName: string;
  clientHost: string;
  scopes: string[];
  requestedScopes: string[];
  createdAt: string;
  lastUsedAt: string | null;
};
