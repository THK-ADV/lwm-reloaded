-- !Ups

-- Imported SYSTEM_ID values are historical only. New accounts have no legacy login.
ALTER TABLE "USERS" ALTER COLUMN "SYSTEM_ID" DROP NOT NULL;
ALTER TABLE "USERS" ALTER COLUMN "CAMPUS_ID" DROP NOT NULL;
DROP INDEX IF EXISTS "USERS_SYSTEM_ID_idx";

-- !Downs

-- Do not invent legacy IDs for accounts created after the switch.
CREATE INDEX IF NOT EXISTS "USERS_SYSTEM_ID_idx" ON "USERS" (lower("SYSTEM_ID"));
