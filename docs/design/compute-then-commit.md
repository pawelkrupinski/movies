# Compute, then commit

The owner approved this rule on 2026-11-30. CLAUDE.md, "Side effects live at the leaves", states it in brief. This
page shows the shape at full length and explains how it is measured.

## The rule

1. **Effects only in adapter classes.** IO means storage and network (Mongo, HTTP, files), the clock, randomness,
   processes, logging and metrics, and mutable shared state. It lives only in leaf classes behind a trait or Protocol:
   a repository, client, clock, sink, store or process runner. A class either performs effects or decides, never both.
2. **Business logic is pure.** A decision is a function over values already read. It does no IO and calls no
   injected clock. It returns a value that describes what should happen (an outcome, a plan, the changes). It does not
   do it.
3. **Orchestrators run in a fixed order: read everything, decide (pure), then write or mutate.** The orchestrator is
   the service or use case that wires adapters to logic. It is thin: it has no business branches and only dispatches
   on the decision. A multi-round process (paging, streaming, chunking) runs read, decide, write per round. Effects are
   never interleaved inside a decision.
4. **Conditional writes are part of the decision's output.** A compare-and-set, an update-if-present or an expected
   version is data the pure function returns. The adapter executes it atomically, and the orchestrator dispatches on
   its answer. Nothing is re-read in the middle of deciding.
5. **Tests follow the split.**
   - Pure decisions get plain unit tests, with no fakes.
   - Orchestrators are tested with the shared in-memory fakes (the `writing-fakes` skill).
   - Adapters get contract and `it` tests against the real thing.
6. **Measured and ratcheted in every language** (see "The measure" below).

The allowed exceptions are these:

- logging and metrics calls in the orchestrator, after the decision;
- a composition root (`AppLoader`, the `modules.*` wiring, a tool's `main`, a page's `init`);
- streaming too large to hold in memory, where each chunk is its own read, decide and write.

## Three examples

### A refresher: an outcome value

The mixed version reads the movie, calls IMDb, reads the clock, compares and writes, all in one method that branches
between the calls. The split version puts every decision in one pure function and leaves the orchestrator in the
fixed order.

```scala
object RatingRefresh {                                   // pure: values in, a value out
  enum Outcome { case Unchanged; case Touched(at: Instant); case Changed(rating: Option[Rating], at: Instant) }

  def decide(movie: Movie, fetched: Option[Rating], now: Instant): Outcome =
    if (fetched == movie.imdbRating) { if (movie.ratingCheckedAt.exists(_.isAfter(now.minus(Stale)))) Outcome.Unchanged else Outcome.Touched(now) }
    else Outcome.Changed(fetched, now)

  def applied(movie: Movie, outcome: Outcome): Option[Movie] = outcome match {
    case Outcome.Unchanged            => None
    case Outcome.Touched(at)          => Some(movie.copy(ratingCheckedAt = Some(at)))
    case Outcome.Changed(rating, at)  => Some(movie.copy(imdbRating = rating, ratingCheckedAt = Some(at)))
  }
}

class RatingRefresher(movies: MovieRepository, imdb: ImdbRatingsSource, clock: Clock, metrics: RatingMetrics) {
  def refresh(id: MovieId): Unit =
    for movie <- movies.find(id); imdbId <- movie.imdbId do
      val outcome = RatingRefresh.decide(movie, imdb.rating(imdbId), clock.instant()) // read, then decide
      RatingRefresh.applied(movie, outcome).foreach(movies.updateIfPresent)          // write
      metrics.recorded(outcome)                                                      // metrics, after the decision
}
```

`RatingRefresh.decide` gets unit tests over plain values, one for each outcome. `RatingRefresher` gets a single
orchestration test over `InMemoryMovieRepository` and a fixed clock.

### A batch job: a plan value

A sweep that walks a collection and deletes, rewrites or keeps each row should not decide row by row between
database calls. It reads a page, returns a `Plan` and executes it. Each page is one round.

```scala
object StaleRowSweep {
  final case class Plan(delete: Seq[RowId], rewrite: Seq[Row], kept: Int)

  def plan(rows: Seq[Row], live: Set[FilmId], now: Instant): Plan = {
    val (dead, alive) = rows.partition(r => !live(r.film) && r.lastSeen.isBefore(now.minus(Grace)))
    val rewritten = alive.flatMap(r => r.normalised.filter(_ != r))
    Plan(dead.map(_.id), rewritten, alive.size - rewritten.size)
  }
}

class StaleRowSweeper(rows: RowStore, films: FilmIndex, clock: Clock) {
  def sweep(): Unit = rows.pages().foreach { page =>                 // one round a page
    val plan = StaleRowSweep.plan(page, films.liveIds(), clock.instant())
    rows.deleteAll(plan.delete)
    rows.replaceAll(plan.rewrite)
  }
}
```

The plan is a value, so a test can assert it is exactly what was intended. A dry run is a log of the plan, with no
extra flag.

### A claim: a compare-and-set value

A claim (a lease, an owner, a task taken by one worker) must not read, decide and write in two round trips. The
decision returns the conditional write, and the adapter executes it atomically.

```scala
object TaskClaim {
  final case class Claim(task: TaskId, expectedVersion: Long, owner: WorkerId, until: Instant)

  def claim(task: Task, worker: WorkerId, now: Instant): Option[Claim] =
    Option.when(task.isOpen(now) && !task.attemptsExhausted)(Claim(task.id, task.version, worker, now.plus(Lease)))
}

class TaskClaimer(tasks: TaskStore, clock: Clock) {
  def take(task: Task, worker: WorkerId): Boolean =
    TaskClaim.claim(task, worker, clock.instant()).exists(tasks.claimIfVersion)   // the adapter's one atomic call
}
```

`tasks.claimIfVersion` is the store's `findOneAndUpdate({_id, version}, ...)`. A false answer means another worker won
the race. The orchestrator dispatches on that answer and never re-reads the task in the middle of the decision.

## Read once

The owner added this rule on 2026-11-30. A value that comes from the world is read once per unit of work, at its
start, and passed down as a value. The world here means the clock, the current date or year, configuration, the
environment and a store's state. A unit of work is a request, a resolve, a tick, a task or a command run. The value is
never re-read in the middle of the work, above all when it can change meanwhile: the time passing midnight or New
Year, a configuration reload, a store written concurrently. Two reads give one unit of work two different answers.

The bad version reads the clock in two places of one decision. A run that starts a moment before midnight on
31 December filters by one day and labels by the next year:

```scala
class ScreeningWindow(clock: Clock) {
  def upcoming(screenings: Seq[Screening]): Report = {
    val today = LocalDate.now(clock)                                  // read 1
    val shown = screenings.filter(s => !s.date.isBefore(today))
    Report(shown, year = Year.now(clock).getValue)                    // read 2: may already be the next year
  }
}
```

The good version reads `now` once, in the orchestrator, and the decision is a pure function of it:

```scala
object ScreeningWindow {                                              // pure
  def upcoming(screenings: Seq[Screening], today: LocalDate): Report =
    Report(screenings.filter(s => !s.date.isBefore(today)), year = today.getYear)
}

class UpcomingPage(screenings: ScreeningStore, clock: Clock) {
  def render(): Report = {
    val today = LocalDate.now(clock)                                  // the one read of this request
    ScreeningWindow.upcoming(screenings.all(), today)
  }
}
```

Read once is not frozen at boot. A long-running worker reads the clock again for each new unit of work, so the first
tick after New Year sees the new year; only the reads inside one unit of work fold into one. The same holds for
configuration (one snapshot per request, not each setting read from a reloading source) and for a store (read the rows
the decision needs, decide, then write with a conditional write, rule 4). A change that touches a call chain reading the clock (or another world value) more than once fixes the WHOLE chain: read once at the chain's root and pass the value down every frame to each former read -- moving a read within the chain is no fix, the chain's row must fall.

## No `synchronized`, and few locks

The owner's rule (2026-12-01): never `synchronized`, and minimise direct locks. Default to an atomic contract:
`AtomicReference` `updateAndGet` / `compareAndSet` over an immutable value, `ConcurrentHashMap` `compute` / `merge`,
`Semaphore`, `CountDownLatch`; single-writer state drained from a queue by one writer; notifications as queue hand-offs,
never `wait` / `notify`. A `ReentrantLock` when none of those makes sense for the invariant, with a one-line why --
never a mechanical swap. It is compute-then-commit applied to threads: decide in a pure swap (or under the lock), write
outside, and hold no lock across IO. The ratchet (`scripts/nosync-report`, `test/resources/synchronized-baseline.tsv`)
only falls: a `synchronized` rise is refused with no trailer, a lock rise needs `Design: <why no atomic structure fits>`.

## The measure

A method or function is a `mixed` row when it is outside an adapter, performs an effect (directly, or by calling an
effect collaborator) and has a cyclomatic complexity of at least the `mixed-cyclomatic` limit of
`test/resources/design-rules.tsv` (3). Every language follows calls (the owner, 2026-12-11 for Python and JS/TS): Scala
through any production method; Python and JS/TS through the functions and methods of the same file (a bare `f()`, a
`self.m()` / `this.m()`), transitively, a cycle reached once -- so moving a file read into a same-file `_read(path)`
helper leaves the deciding caller a row, while the helper itself, a thin IO leaf under the limit, is none. Since
2026-12-19 calls into another file are followed too: JS/TS through a bare call of another classic script's global and a
call through an import naming the function (`design_lint.reaching`), so moving the IO to another file hides nothing;
Swift and Kotlin through a call on a value whose declared type reaches an effect (`prefs: UserPreferences`,
`client: HiddenFilmsClient`, `http: OkHttpClient`), a protocol or interface taking its implementations' effects
(`mobile_facts.effect_reach`) -- a value type declared beside an adapter, performing none, reaches nothing. The rows are frozen and only fall. A new row, or a row whose number rises, fails
the push unless its commit carries `Design: <why>`.

**A branch that only dispatches on a pure decision's result does not count** (the owner, 2026-12-04). A `match`, `if`
or `switch` is a DISPATCH HEAD, and its branches leave the count, when both hold:

- its scrutinee is a decided value: a call into a non-adapter (a pure decision) over values, a val bound to one, a
  member of one, its negation -- or, in Scala, a parameter whose cases take the user's own types apart (the caller
  decided); and
- each arm is straight: values and calls over values, at most one of them an effect (a log line is none), no guard, no
  `else if`, no lambda, no operator outside a log line's interpolation.

Still counted: deciding inline (a condition built from values read in the method itself, `&&` / `||`, a comparison),
guards, fat arms (two effects, or computation), a decision on an effect's own result (`repo.find(id) match`, `Try { ... }
match`, a `fold` running IO in its lambda), a head nested in another decision, and a head reached after IO that follows an
earlier head (IO interleaved between decisions). The head is read from the source (Scala's `ratchets.quality.ThinDispatch`,
Python's `python_facts.dispatch_heads`, JS's `facts.js` `dispatchOf`) and its effects from the measure's own facts: in
Scala the effect sites on its lines, in Python and JS the injected effects, the calls into an adapter module and the calls
of a function of the same module that reaches an effect. A row's number is the decisions that count.

There is ONE exemption rule, the same in every language. Scala's older 2026-12-01 exemption (a method whose every
branching construct is a head, arms merely decision-free) is retired (the owner, 2026-12-04): it hid arms with several
effects, IO lambdas and `Try { ... }` or `fold` scrutinees. An example and its counterexample:

```scala
// not mixed: cyclomatic 4, its 3 dispatch branches left out -- 1
RetiredPlan.of(stampsOf(screenings), stampsOf(slots), roster, cutoff) match {
  case Plan.Delete(screeningRows, slotRows) => deleteRows(screenings, slots, screeningRows, slotRows)
  case Plan.Refused(retired, stored)        => logger.warn(s"refusing to retire ${retired.size} of $stored"); none
  case Plan.Unreadable                      => none
}
// mixed (4, or 5 beside an inline decision): the Delete arm deletes twice -- a fat arm, so the head's 3 branches count
  case Plan.Delete(screeningRows, slotRows) => deleteFrom(screenings, screeningRows); deleteFrom(slots, slotRows)
```

- **Python and JS/TS:** `vendor/ratchets/python/ratchets/design_lint.py` writes the `mixed <file>:<function>` rows of
  `test/resources/design-baseline.tsv`. An effect there is an injected one used directly, or a call into the module
  of an `adapter` row.
- **Scala:** the measure has two halves, both run by `scripts/quality-report` and by the pre-push `sbt` check.
  - `sbt effectSites` (`vendor/ratchets/.../bytecode/MixedEffects.scala`) reads the production class files. An effect site is a call that
    reaches IO, placed on its source line. The call can reach IO directly: the coupling report's effect calls (the
    system clock, environment, files, processes, threads, randomness), a call on an injected `java.time.Clock`,
    `Random` or executor, or a driver call that runs a request (a Mongo collection's or an Observable's run, an HTTP
    send). It can also reach IO through any production method that does: its lambdas and nested defs count, and so
    does virtual dispatch, so a call on `MovieRepository` reaches `MongoMovieRepository`'s driver calls. A driver's
    value builders (`Filters`, `Updates`, a request builder, a result's accessors) are not IO. Logging and metrics
    never count.
  - An **adapter** is one of three things: a top-level type that implements a production trait or abstract class (a
    port) and does IO itself; a type of the `clients` package; or a source that an `adapter<TAB>scala<TAB><path>` row
    of `design-rules.tsv` names (a source, or a directory ending in `/`). The calls of adapters and of composition
    roots (`modules.*`, `AppLoader`, a `main`) are not sites.
  - `ratchets.quality.MixedMethods` joins the sites with each method's cyclomatic number, computed by the quality module's
    scalameta measure. The rows go to `test/resources/scala-mixed-baseline.tsv`, except a method or call chain kept on purpose:
    its dated, reasoned row is in `test/resources/scala-mixed-exceptions.tsv` (2026-12-09), which holds it to its limit.
  - The same sites measure read once: a method holding two or more sites whose path ends in a wall-clock read (an
    injected `Clock`'s `instant` or `millis`, a `java.time` type's `now`, `System.currentTimeMillis`) is a
    `clock-reads <path>:<Owner.method>` row of the same baseline, whatever its complexity, under the same `Design:`
    trailer (`limit clock-reads 1`). A monotonic read (`nanoTime`, a stopwatch) is a duration, not counted.
    The unit is the call chain, one row at its root; a read counts once however many call lines or frames reach it. A task
    handed to a scheduler or executor (a `Runnable` or `Callable` lambda, a `run` or `call`) is a unit of its own: the call
    that arms it reaches none of its reads (they run later, on the scheduler), and the task's own reads are a
    `<Owner.method>#task` chain charged at its lambda. A scheduler's registration stamp and a tick's body are two units.
  - The same chain rule reads every other source once (the owner, 2026-12-02: "anything stateful fetched twice in a call
    chain without a good reason is a smell"): a call chain reaching one adapter read entry point (`find*`, `get*`, `read*`,
    `load*`, `fetch*`, `list*`, `count*`, `exists*`, ...: the first adapter method on the site's path, or the IO call itself
    for a direct file or environment read) on two source lines is a `repeat-reads <path>:<Owner.method>` row at its root,
    under the same `Design:` trailer (`limit repeat-reads 1`). A loop is one line (a paging or streaming round reads once per
    round); a deliberate second read -- a read-your-write check after our own write, a compare-and-set retry's refetch --
    carries `// reread: <why>` on its line (or the line above). The measure sees the method, never its arguments: `find(a)`
    and `find(b)` on two lines are a row too -- fetch them in one call.
  - `scripts/quality-report --out DIR` keeps `explain.tsv`: each mixed row with the path by which it reaches
    IO (the ratchets library ranks none since 2026-12-20; `scripts/ratchet-explain` reads it). That file is the work list.

The Scala measure has known limits. A call through a `Function` value that the method was handed is not followed. Mutable
shared state is not detected as an effect. A type that implements a port and also does IO itself counts as an adapter
even when it also decides; splitting such a type is review's job.
