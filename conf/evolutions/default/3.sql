-- !Ups

-- Imported accounts may share an identifier. Reject ambiguous logins without dropping historical rows.
CREATE INDEX "USERS_CAMPUS_ID_idx" ON "USERS" (lower("CAMPUS_ID"));
ANALYZE "USERS";

INSERT INTO "DEGREES" ("ID", "LABEL", "ABBREVIATION", "LAST_MODIFIED")
SELECT gen_random_uuid(), 'Sonstiges', 'Sonstiges', now()
WHERE NOT EXISTS (
  SELECT FROM "DEGREES" WHERE "INVALIDATED" IS NULL
    AND (lower("LABEL") = 'sonstiges' OR lower("ABBREVIATION") = 'sonstiges')
);

-- !Downs

-- Keep the degree, which may have existed before this migration or now have students.
DROP INDEX "USERS_CAMPUS_ID_idx";
