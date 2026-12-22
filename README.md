# LWM backend

Scala 3 and Play with Slick and PostgreSQL. See [AGENTS.md](AGENTS.md) for engineering and review guidelines.

## Verify a change

Use JDK 25 to match CI and Docker. JDK 21 also works locally.
The project pins the sbt version in `project/build.properties`.

```sh
sbt check
```

The GitHub Actions `Check` job runs the same command. It checks Scala and sbt formatting, checks Scalafix rules,
compiles the application and tests, then runs the full suite. It leaves source files unchanged.

- `sbt 'testOnly dao.LabworkApplicationDaoSpec'` runs one suite.
- `sbt format` applies Scalafix and formats Scala and sbt files. Inspect the resulting diff.
- `sbt stage` produces the deployment package.

## Test isolation

Tests run as a regular user in a forked JVM. The first run downloads native PostgreSQL 19 binaries through sbt.
No Docker daemon, installed database, local Keycloak configuration or live service credentials are required.

Use `DatabaseSpec` or `PostgresDbSpec` for database tests and `LwmFakeApplication` for Play integration tests.
They share a loopback-only PostgreSQL process per test run. Each application gets a fresh database.
The test JVM owns the process and cleans up its data on exit. Never point tests at a personal or production database.
Keep external responses local, as in `BlacklistApiServiceSpec`.

## Database schema

Production runs PostgreSQL 18 or later. [Play Evolutions](https://www.playframework.com/documentation/3.0.x/Evolutions)
in `conf/evolutions/default` own the schema and apply pending changes when the application starts.
`1.sql` creates the tables that existed before and skips them in an established database.
Put every schema change into a new numbered file. An applied file must not change any more.

A separate production configuration such as `conf/application-prod.conf` needs the `slick.dbs.default` and
`play.evolutions.db.default` blocks of `conf/application.conf`. Both use the existing `database` settings.
The database user has to own the tables and needs `CREATE` on the schema `public`, which PostgreSQL 15 and later only
grant to the owner of the database. Back up the database before a deployment that changes the schema.

### Permanent deletion rollout (evolution 6)

Evolution 6 runs on startup and permanently removes previously invalidated records and their owned details.
Disabled accounts retain their CampusIDs and the original timestamp in `USERS.DISABLED_AT`. Revoked grants
and grants of retired roles are removed. A rollback requires restoring a full PostgreSQL backup. The application's
JSON export is incomplete for this purpose.

1. Rehearse the upgrade on a disposable restore at evolution 5. Check references to retired records, especially
   rooms and semesters, and verify that each appointment and its group belong to the same labwork.
2. Resolve conflicts in the source data before deployment. A surviving reference to a retired shared record or a
   group from another labwork aborts the migration. Verify historical results, disabled accounts and permissions
   after the rehearsal.
3. Stop old writers, take a fresh backup and deploy backend and UI together. The DELETE routes for rooms,
   semesters, labworks and report cards are gone. List requests that still send the removed `valid` parameter
   get a 400.

If the migration aborts, its changes are rolled back, but Play records evolution 6 as `applying_up` and refuses
every further start. Fix the reported conflict, run `DELETE FROM play_evolutions WHERE id = 6;` and start the
backend again. Never mark the evolution as resolved. Play would then treat it as applied and start the backend
on the old schema.

Deleting a schedule now removes its groups and withdraws publication in the same transaction. If report cards
exist, the client must confirm their deletion with `includeReportCards=true`. This also deletes individual marks,
annotations and reschedulings. Any recorded exam result, including FastForward or Fire, blocks the reset.
It also keeps the student in their group, because removing them would delete the report card behind the result.
No endpoint deletes results, so both become permanent once a labwork has been evaluated.

### CampusID rollout

For a local run, set `keycloak.authUrl` to the same Keycloak base URL as the UI,
`keycloak.realm = "LWM"` and `keycloak.clientId = "lwm-backend"` in your local configuration.
The old `keycloak.api` block is unused. Only administrative sync needs a client secret.

Deploy the backend and UI together. For an existing installation that still needs account consolidation,
run the reviewed, data-specific migration once on evolution 3 **before** starting this backend. Skip this
manual step on a fresh database or after successful consolidation. Play never merges accounts automatically.

Evolution 4 makes the legacy `SYSTEM_ID` optional and removes its index. Evolution 5 enforces a unique,
case-insensitive CampusID even for deactivated accounts. It converts the old `???` placeholder to NULL.
Multiple unlinked accounts may have NULL. Empty or space-padded IDs and unresolved duplicates stop the
upgrade. Resolve them before retrying. An existing unique index from the private migration is reused.

CampusID is the only login and human-readable identifier. Affiliation precedence is `professor` (lecturer),
`employee`/`staff`, then `student`. A move to staff clears current enrollment and preserves the
matriculation number for past results. Both the report card and the examination office spreadsheet
export the full matriculation number as text, including leading zeros.

- `POST /users` synchronizes the profile and returns the user with `authorities` in one transaction.
  Login requires a matching global basic role or global admin access. Course grants stay scoped.
  Use `GET /authorities` for subsequent refreshes. A 409 triggers one registration attempt.
- The generic `PUT /users/:id` was removed. Use `PUT /usersSync/:id` to refresh from Keycloak
  or add `?preview=true` to inspect changes first. `PUT /usersSync` selects active linked accounts only.
- Partner suggestions and checks use `campusId`. Submissions still reference UUIDs.
  `POST /users/resolveByName` returns `campusIds`. `POST /users/byCampusIds?map=campusId` returns identifiers only.
- `PUT /service/mergeUsers` takes account UUIDs. The retained `origin` must have a CampusID.
  Resolve active course or privileged global grants on `drop` before merging.

### CampusID study programs

Login and administrative sync use the same [mapping](app/keycloakapi/KeycloakUser.scala).
For the four supported informatics bachelor programs the current LWM catalogue uses these abbreviations.

| Study program | Accepted `campus-study-program` codes | LWM |
|---|---|---|
| Allgemeine Informatik | IFB, INF, AI | AI |
| Medieninformatik | MIB, MI | MI |
| IT-Management | ITM | ITM |
| Wirtschaftsinformatik | WII, WI | WI |

Codes are case-insensitive. For multiple codes the first match with an active degree wins.
Unknown or missing codes fall back to `Sonstiges`. This includes engineering, Technische Informatik
and Verbundstudium even when their degrees exist in LWM. The existing master mappings remain in place.

## Production with Docker Compose

The `docker-compose.yaml` of the whole stack lives on the server, next to the checkouts of this repository and `lwm-ui`.
Its `backend` service builds this directory (`build.context: lwm-reloaded`). The build copies `conf/application-prod.conf`
into the image. Set `keycloak.authUrl`, `keycloak.realm = "LWM"` and `keycloak.clientId = "lwm-backend"` there.
Use `keycloak.clientSecret = ${?LWM_KEYCLOAK_CLIENT_SECRET}` to keep the value out of the image.
The Docker build context excludes the development configuration and the legacy `keycloak.json`.
Use the same issuer in the UI and backend. Play accepts tokens for `lwm-frontend-prod` in production and
`lwm-frontend-dev` during development. Login uses public signing keys. For administrative user sync,
provide the `lwm-backend` secret as `LWM_KEYCLOAK_CLIENT_SECRET` at runtime. The old `keycloak.json`
and master realm client are no longer used.
Run these commands in the directory containing that file:

```sh
docker compose build backend
docker compose up -d backend
```

The PostgreSQL image refuses to start on the data of an older major version. For a new major version, dump the database,
switch to a new volume and restore the dump into it. The previous volume stays untouched as a way back.

## Database performance

For changes to queries, database calls, indexes or schema, measure before editing and repeat after the change.
For new operations, record the first baseline. Use a focused test with the embedded server and repeatable fixtures.

1. Record the PostgreSQL version, dataset sizes and distribution. Include a realistic large case.
   Use the same hardware, data and settings for both revisions. Refresh planner statistics with `ANALYZE` after seeding.
2. Warm up the JVM and database. Time repeated runs of the complete DAO operation, including result mapping.
   Exclude setup and reset writes between samples. Record the sample count, median and, with enough samples, p95.
3. Count SQL calls and inspect the generated SQL with `EXPLAIN (ANALYZE, BUFFERS)` on disposable data.
   It executes the statement. Check actual rows, loops, buffer reads, sort/hash memory and spills.
   Consider transferred bytes and JVM allocations when materializing results.
4. Report the comparison, any trade-offs and how to reproduce it. Investigate regressions before handoff.
   Local timings are for comparisons. Confirm production-sensitive decisions on a matching PostgreSQL version.

`EndpointBenchmark` sends the requests of `lwm-ui` through routing, authorization, SQL and JSON. It reports latency,
allocations, response size, statements and rows. It writes to the database, so it needs a disposable copy of representative
data and only accepts a name ending in `_bench`:

```sh
createdb -T lwm lwm_bench && vacuumdb --analyze lwm_bench
BENCH_DB_URL=jdbc:postgresql://localhost:5432/lwm_bench sbt 'Test/runMain benchmark.EndpointBenchmark'
```

Set `BENCH_DB_USER` and `BENCH_DB_PASSWORD` if needed. An argument such as `"dashboard|groups"` selects scenarios by name. `BENCH_OUT=result.json` saves the numbers.
