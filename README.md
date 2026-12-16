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
