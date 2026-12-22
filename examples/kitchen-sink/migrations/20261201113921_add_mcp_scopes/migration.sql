-- AlterTable
ALTER TABLE "McpConnection" ADD COLUMN     "requestedScopes" TEXT NOT NULL DEFAULT '[]',
ADD COLUMN     "scopes" TEXT NOT NULL DEFAULT '[]';
