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

## Production with Docker Compose

The `docker-compose.yaml` of the whole stack lives on the server, next to the checkouts of this repository and `lwm-ui`.
Its `backend` service builds this directory (`build.context: lwm-reloaded`). The build copies `conf/application-prod.conf`
and `conf/keycloak.json` into the image, so both have to exist before it and a change to them needs a new build.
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

Set `BENCH_DB_USER` and `BENCH_DB_PASSWORD` if needed. An argument such as `"dashboard|statistics"` selects scenarios by name. `BENCH_OUT=result.json` saves the numbers.
