/*
  Warnings:

  - You are about to drop the `McpRateLimit` table. If the table is not empty, all the data it contains will be lost.

*/
-- AlterTable
ALTER TABLE "McpConnection" ALTER COLUMN "scopes" SET DEFAULT '[]',
ALTER COLUMN "requestedScopes" SET DEFAULT '[]';

-- DropTable
DROP TABLE "McpRateLimit";
