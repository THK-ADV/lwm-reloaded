# LWM backend

## Engineering principles

- Solve the actual problem with the simplest correct implementation. Keep the diff focused and remove complexity made obsolete by the change.
- Choose data structures and algorithms for the expected volume and access patterns. Consider time and space together. Avoid repeated scans, redundant copies, unbounded concurrency and unnecessary round trips.
- Introduce an abstraction or dependency only for a concrete benefit today. Prefer existing platform capabilities and local conventions.
- Make control flow, data ownership and invariants easy to follow. Use comments for constraints or decisions the code cannot express.
- Preserve behavior and public contracts unless the task changes them. Check both ends of a changed API, including roles, failures and date/time semantics.
- Protect local changes, credentials and data. Never weaken a check, silence a diagnostic or discard a meaningful test to make a change pass.

## Scala and LWM

- This code mixes functional and object-oriented Scala with a pragmatic preference for functional style. Prefer immutable data, pure functions and explicit transformations where they improve clarity.
- Use mutation and side effects when they simplify the code or improve performance. Use classes and traits where they fit Play, Guice and Slick. Keep the code understandable without advanced functional programming knowledge. Avoid clever type machinery and extra effect layers.
- Keep request processing asynchronous. Avoid blocking waits, N+1 queries and loading rows or columns you do not need.
- Enforce authorization on the server, including course scope. A 409 from `AuthorityAction` triggers registration in the UI. Check `conf/routes`, status codes and JSON formats against the UI when changing a contract.
- Preserve local calendar days and clock times across database and JSON boundaries. Check scheduling around daylight-saving transitions.

## Verification

- Run `sbt check` before handoff. Iterate with `sbt 'testOnly dao.LabworkApplicationDaoSpec'` or the relevant suite. `sbt format` rewrites sources and build files.
- Demonstrate every behavior change. Extend focused tests for realistic regressions, especially authorization, data integrity, API contracts and time handling. Use local fixtures for external services.
- Run database tests and benchmarks only on disposable databases. Use the embedded PostgreSQL setup in [README](README.md).
- For every change to database access, queries, indexes or schema, benchmark the affected operation. Measure the baseline first and compare with the same representative data and settings. For a new operation record its initial baseline.
- Inspect generated SQL and query plans. Report dataset, latency, query count, rows processed, memory and data transfer where relevant. Investigate regressions. Include evidence in the PR or completion report.

## Review and feedback

- Always review your own diff before finishing. Look for simpler code, unnecessary work or allocations, missed callers and regressions. Report what you verified, the observed results and any gaps.
- Start an independent review only on explicit request. Respect review-only requests.
- Preferred implementation models are Claude Opus 5.6 (xhigh) or GPT-6.3 Astra (high). Self-review uses the implementing model. For independent review use GPT-6.2 Sol or GPT-6.3 Astra (high). Record the actual agent, model and reasoning effort for each role in the PR or completion report.
- For each finding give evidence and a proposed fix. Score importance (impact), urgency (time sensitivity) and confidence (certainty) separately from 0 to 10.
- Only auto-fix in-scope findings with a concrete benefit and confidence of at least 9/10. Investigate serious lower-confidence findings and flag remaining uncertainty.
- When a mistake recurs, identify its cause and suggest the smallest effective improvement. Prefer a clearer API, test, type or tool where possible. Seek maintainer approval for changes to principles, review policy or quality gates.
