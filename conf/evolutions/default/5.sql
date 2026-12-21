-- !Ups

-- Installations already consolidated offline have these same constraints.
-- Unresolved duplicates must stop deployment. Disabled accounts still reserve their login.
UPDATE "USERS" SET "CAMPUS_ID" = NULL WHERE "CAMPUS_ID" = '???';
ALTER TABLE "USERS" DROP CONSTRAINT IF EXISTS "USERS_CAMPUS_ID_valid";
ALTER TABLE "USERS" ADD CONSTRAINT "USERS_CAMPUS_ID_valid"
  CHECK ("CAMPUS_ID" NOT IN ('', '???') AND "CAMPUS_ID" = btrim("CAMPUS_ID"));
CREATE UNIQUE INDEX IF NOT EXISTS "USERS_CAMPUS_ID_unique" ON "USERS" (lower("CAMPUS_ID"));
DROP INDEX IF EXISTS "USERS_CAMPUS_ID_idx";
ANALYZE "USERS";

-- !Downs

-- Keep uniqueness and validity: a private migration may already have established them.
CREATE INDEX IF NOT EXISTS "USERS_CAMPUS_ID_idx" ON "USERS" (lower("CAMPUS_ID"));
