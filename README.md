# LWM backend

Scala 3 and Play with Slick and PostgreSQL. See [AGENTS.md](AGENTS.md) for engineering and review guidelines.

## Verify a change

Use JDK 25 like CI and Docker.

```sh
sbt check                                       # what CI runs
sbt 'testOnly dao.LabworkApplicationDaoSpec'    # one suite
sbt format                                      # applies Scalafix and Scalafmt
```

The first run downloads native PostgreSQL 19 binaries. Docker, a database or credentials are not needed.
Use `DatabaseSpec` or `PostgresDbSpec` for database tests and `LwmFakeApplication` for Play integration tests.
They share one PostgreSQL process per run, and each application gets a fresh database.

## Database schema

Production runs PostgreSQL 18 or later. [Play Evolutions](https://www.playframework.com/documentation/3.0.x/Evolutions)
in `conf/evolutions/default` own the schema and apply pending changes when the application starts.
Put every schema change into a new numbered file. An applied file must not change any more, not even its comments.

## Deleting schedules

Deleting a schedule also deletes its groups and unpublishes the labwork. Report cards block it until the client
confirms with `includeReportCards=true`, which deletes them with all marks, annotations and moves.
A recorded result always blocks it, and also blocks removing that student from the group. Only an explicit decision
can be withdrawn. The student then has no result until the next evaluation.

## CampusID

For a local run, set `keycloak.authUrl` to the Keycloak base URL of the UI, `keycloak.realm = "LWM"` and
`keycloak.clientId = "lwm-backend"`. Outside of production Play accepts tokens for the client `lwm-frontend-dev`.
Only the sync with Keycloak needs a client secret.

CampusID is the only login. It is unique regardless of case, even among deactivated accounts, and only unlinked
accounts have none. [KeycloakUser](app/keycloakapi/KeycloakUser.scala) maps affiliations to a status and study
programs to a degree, or to `Sonstiges` without a match. A move to staff clears the enrollment and keeps the
matriculation number for past results.

`POST /users` creates or updates the account of the token. Other endpoints answer 409 if there is none yet, which makes
lwm-ui register the user once. `PUT /usersSync/:id` refreshes one account from Keycloak, `?preview=true` only shows
the change, and `PUT /usersSync` refreshes all linked accounts.

`PUT /service/mergeUsers` takes the UUIDs of two accounts. The retained `origin` must have a CampusID, and `drop` must
not have a role in a course. `POST /users/resolveByName` returns CampusIDs, `POST /users/byCampusIds` accounts.

## Benchmarks

Compare both revisions on the same hardware with the same realistic data. Run `ANALYZE` after seeding, warm up the JVM,
and compare medians and the plans of `EXPLAIN (ANALYZE, BUFFERS)`.

`EndpointBenchmark` sends the requests of `lwm-ui` through routing, authorization, SQL and JSON. `WriteBenchmark`
measures the writes of the DAOs and the backup. Both write, so they only accept a database whose name ends in `_bench`:

```sh
createdb -T lwm lwm_bench && vacuumdb --analyze lwm_bench
BENCH_DB_URL=jdbc:postgresql://localhost:5432/lwm_bench sbt 'Test/runMain benchmark.EndpointBenchmark'
```

Set `BENCH_DB_USER` and `BENCH_DB_PASSWORD` if needed. An argument such as `"dashboard|groups"` selects scenarios by
name. `BENCH_OUT=result.json` saves the numbers of `EndpointBenchmark`.
