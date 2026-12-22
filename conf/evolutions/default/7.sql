-- !Ups

-- One atomic statement even with autocommit. Play unescapes doubled semicolons.
DO $migration$
BEGIN
  -- A student has either passed a labwork or not. The rows per entry type become one, passed if all of them were.
  -- The numbers 3201 and 3207 marked results which were decided explicitly.
  CREATE TEMPORARY TABLE results ON COMMIT DROP AS
    SELECT "STUDENT", "LABWORK", bool_and("BOOL") AS passed, bool_and("INT" IN (3201, 3207)) AS explicit,
      max("LAST_MODIFIED") AS last_modified
    FROM "REPORT_CARD_EVALUATION" GROUP BY "STUDENT", "LABWORK";;
  TRUNCATE "REPORT_CARD_EVALUATION";;
  ALTER TABLE "REPORT_CARD_EVALUATION" DROP COLUMN "ID", DROP COLUMN "LABEL", DROP COLUMN "BOOL", DROP COLUMN "INT";;
  ALTER TABLE "REPORT_CARD_EVALUATION" ADD COLUMN "PASSED" boolean NOT NULL, ADD COLUMN "EXPLICIT" boolean NOT NULL,
    ADD CONSTRAINT "REPORT_CARD_EVALUATION_pkey" PRIMARY KEY ("STUDENT", "LABWORK");;
  DROP INDEX "REPORT_CARD_EVALUATION_STUDENT_LABWORK_idx";;
  INSERT INTO "REPORT_CARD_EVALUATION" ("STUDENT", "LABWORK", "PASSED", "EXPLICIT", "LAST_MODIFIED")
    SELECT "STUDENT", "LABWORK", passed, explicit, last_modified FROM results;;
  ANALYZE "REPORT_CARD_EVALUATION";;

  -- The patterns of a labwork become its rules, see EvaluationRule. Patterns with a minimum of 0 were always met.
  ALTER TABLE "LABWORK" ADD COLUMN "EVALUATION_RULES" jsonb NOT NULL DEFAULT '[]';;
  UPDATE "LABWORK" l SET "EVALUATION_RULES" = p.rules
    FROM (
      SELECT "LABWORK", jsonb_agg(jsonb_build_object('entryType', "ENTRY_TYPE", 'min', "MIN")
        ORDER BY "ENTRY_TYPE", "MIN") AS rules
      FROM "REPORT_CARD_EVALUATION_PATTERN" WHERE "MIN" > 0 GROUP BY "LABWORK"
    ) p
    WHERE p."LABWORK" = l."ID";;
  DROP TABLE "REPORT_CARD_EVALUATION_PATTERN";;
END;;
$migration$;

-- !Downs

-- The results per entry type cannot be reconstructed. Restore the pre-upgrade database.
DO $$ BEGIN RAISE EXCEPTION 'Restore the backup taken before evolution 7';; END;; $$;
