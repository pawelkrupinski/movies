package tools

import clients.{HttpTmdbClient, TmdbClient}
import models.{ArchivedScrape, Country}

import java.time.{Clock, ZoneOffset}

/**
 * The archive replay over ONE given fetch — every cinema detail and every external lookup
 * answered by `fetch` and nothing else — seeded with `rows`. Shared by the specs that replay a
 * corpus against recorded answers: the hard-cluster convergence spec and the identity query
 * coverage gate, which must ask exactly the questions the replay asks.
 */
object FetchReplayWiring {

  def apply(country: Country, storage: ConvergenceStorage, rows: Seq[ArchivedScrape], fetch: HttpFetch,
            fixtureRoot: settings.FixtureRoot = settings.FixtureRoot.RepositoryRelative,
            clock: Clock = Clock.fixed(TestWiring.FixedInstant, ZoneOffset.UTC),
            fillTurns: Option[scala.concurrent.duration.FiniteDuration => Turns] = None, environment: Env = Env.of(),
            venuePages: services.venuepages.VenuePageStore => services.venuepages.VenuePageStore = identity,
            /** The recording's capture of the listings prod's model kept for their facts alone ([[ProdRetained]]). */
            retained: Seq[services.identity.measures.Listing] = Nil): ArchiveReplayWiring = {
    CorpusFixture.seedInto(storage.archive, rows)
    val language = country.language
    val fixed    = clock
    // The tree is never reached (every answer comes from `fetch`); it is named only because the
    // wiring requires one.
    new ArchiveReplayWiring(country, storage.archive, None, storage, s"enrichment-${country.code}", fixtureRoot,
      environment = environment) with RecordedWorld {
      override lazy val clock: java.time.Clock = fixed
      override def recordedRetained: Seq[services.identity.measures.Listing] = retained
      // Ordering, not timing: the whole cascade on the calling thread, so the only
      // nondeterminism left is the seeded arrival order.
      override lazy val backgroundBudget: ExecutionBudget = new SameThreadExecutionBudget
      override lazy val httpFetch: HttpFetch       = fetch
      override lazy val enrichmentFetch: HttpFetch = fetch
      // Held in memory: its daemon flusher outlives the pass and would re-create the
      // pass's database after `afterAll` dropped it. Uptime has no part in the claims.
      override lazy val uptimeMonitor = new services.UptimeMonitor(None, clock = clock, sleep = _ => ())
      // `venue_pages` through `venuePages`: a pass may run its own, one whose writes misbehave.
      override lazy val venuePageStore: services.venuepages.VenuePageStore = venuePages(newVenuePageStore)
      // The identity lookup fill's turns between its asks: `fillTurns` when the caller names them (a replay that never
      // waits in real time), else production's.
      override protected def lookupFillTurns: scala.concurrent.duration.FiniteDuration => Turns =
        fillTurns.getOrElse(super.lookupFillTurns)
      // A stub key: the answers are replayed, and a keyless client short-circuits
      // before it reaches the fetch at all.
      override def tmdbClientOver(http: HttpFetch): TmdbClient =
        new HttpTmdbClient(http, apiKey = Some(settings.TmdbApiKey("replay")), language = language,
          bodies = tmdbJsonBodies)
    }
  }
}
