---
name: writing-fakes-movies
description: Movies' own fakes and seams — InMemoryMovieRepository under the real MovieCache, the HttpFetch port's named fakes and decorators, scripts/lib's in-memory seams and their contract suites. Use with the global writing-fakes skill (the principles) before writing any Fake*/Stub*/InMemory* test double in movies, or when a change to a real implementation forces a parallel change to its fake.
---

# Fakes in movies

**Principles: the global `writing-fakes` skill** (`~/.claude/skills/writing-fakes/SKILL.md`). Draw the seam so that a
fake never re-implements business logic: put the logic in a shared outer class, a default method or an extracted
helper, and hold the real and the fake implementation to one contract suite. This page lists only what movies
already has. Reuse these before writing a new double (CLAUDE.md, "Share business logic between real and fake
implementations" and "A family of implementations is reviewed as one").

- **The two-layer split, in movies.** `MovieCache` is concrete: Caffeine, write-through and event publishing. It sits
  over the `MovieRepository` trait, with Mongo or in-memory behind it. Tests inject `InMemoryMovieRepository` and get
  the real cache semantics for free. `InMemoryMovieRepository` honours `MovieRepository`'s write-through contract, so
  callers never need `isInstanceOf`.
- **The HttpFetch port** ("A port's cross-cutting concerns are decorators"). A stub is one of the named pure fakes:
  `ConstantHttpFetch`, `ScriptedByUrlHttpFetch` (`new ScriptedByUrlHttpFetch(url => body)`), `FailingHttpFetch`. A
  wrapper extends `ForwardingHttpFetch`, never the bare trait. Retry, pacing, memoizing and counting are the shared
  decorators (`RetryingHttpFetch`, `PacedHttpFetch`, `MemoizedHttpFetch`, `CountingHttpFetch`), the same ones in
  production and tests. Never write a spec-local `new GetOnlyHttpFetch { ... }` or a copied `isOverload`.
- **External-service clients** are tested against a recorded response replayed from disk, never hand-written mock
  JSON (the `record-client-fixtures` skill).
- **Python tools** (`scripts/lib`): each seam has one real and one in-memory implementation sharing its rules, held
  by one contract suite:
  - `tool_files` (`Files`);
  - `tool_state` (JSON/TSV state, `KeyValue` over SQLite);
  - `tool_http` (`Http`);
  - `tool_git`'s `GitRepo` (`SubprocessGitRepo` against temporary repositories, `InMemoryGitRepo` over a commit graph);
  - `tool_github`'s `GitHub` (the `gh` binary, or `InMemoryGh`).

  Unit tests use the in-memory ones. Real files and real repositories are kept for integration tests where the
  filesystem is the behaviour.
- **Where shared test doubles live:** testkit and itkit, and the `*/src/test/scala/services/...` patterns that wire
  fakes and in-memory implementations. Extend a neighbouring one rather than inventing a new style. Name a double
  after its concept (`InMemoryMovieRepository`), never `FakeRepository`.
