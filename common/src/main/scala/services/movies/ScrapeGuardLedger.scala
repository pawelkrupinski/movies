package services.movies

import models.Cinema
import org.bson.{BsonDocument, BsonInt32, BsonString}
import tools.{Versioned, VersionedWrite}

/** What the scrape-health guards remember about one venue between ticks.
 *
 *  `sourceKey` is the upstream listing (`CinemaScraper.sourceKey`) whose scrape last
 *  LANDED — the source the stored corpus came from, so a tick from a different source
 *  is a rewire rather than a degraded fetch (see [[ScrapeHealth.isRewire]]). `None`
 *  for a venue no scrape has recorded one for yet.
 *
 *  The two counters are how many ticks running each guard has rejected the venue
 *  (see [[ScrapeHealth.depth]] / [[ScrapeHealth.breadth]]). */
final case class ScrapeGuardState(
  sourceKey:         Option[String] = None,
  depthRejections:   Int            = 0,
  breadthRejections: Int            = 0
)

object ScrapeGuardState {
  val Fresh: ScrapeGuardState = ScrapeGuardState()

  /** A state as the venue's archive document stores it, under its `guard` field. */
  def encode(state: ScrapeGuardState): BsonDocument = {
    val guard = new BsonDocument()
      .append("depthRejections", new BsonInt32(state.depthRejections))
      .append("breadthRejections", new BsonInt32(state.breadthRejections))
    state.sourceKey.foreach(key => guard.append("sourceKey", new BsonString(key)))
    guard
  }

  /** A stored state; a missing count reads as none. */
  def decode(guard: BsonDocument): ScrapeGuardState = {
    def int(name: String) = Option(guard.get(name)).filter(_.isInt32).map(_.asInt32.getValue).getOrElse(0)
    ScrapeGuardState(
      sourceKey         = Option(guard.get("sourceKey")).filter(_.isString).map(_.asString.getValue),
      depthRejections   = int("depthRejections"),
      breadthRejections = int("breadthRejections"))
  }
}

/**
 * Where the scrape-health guards keep [[ScrapeGuardState]] between ticks.
 *
 * It has to OUTLIVE the process. The guards' grace — "reject a thin tick N times,
 * then accept it" — only ever ends if the rejection count survives from one tick to
 * the next, and ticks are an hour (PL) to fourteen hours (US) apart: longer than a
 * worker pod reliably lives on a busy deploy day. Held in memory, the count reset on
 * every rollout — Braniewo's Baszta, 2026-09-23, counted 1, 2, 1, 1, 1 across the
 * day's pod changes and never reached its give-up threshold, so the site kept
 * serving a wrong source's showtimes. The same goes for the recorded source key: a
 * rewire must still be recognised on the first tick after a restart.
 *
 * [[InMemoryScrapeGuardLedger]] for tests and Mongo-less wiring;
 * `services.scrapes.MongoScrapeGuardLedger` in production. Neither holds rules — the
 * decisions live in [[ScrapeHealth]] and the listing intake.
 */
trait ScrapeGuardLedger {
  /** The venue's remembered state with the version it was read at, [[ScrapeGuardState.Fresh]] at version 0 when
   *  there is none — and None when it could not be READ. The two are not the same answer: a venue judged as Fresh
   *  whose state is then written back resets the rejection count it was carrying. */
  def read(cinema: Cinema): Option[Versioned[ScrapeGuardState]]

  /** `state` as the venue's, only while its version is still `expected` (what [[read]] answered): a landing that
   *  read the venue before another landing wrote it learns so ([[VersionedWrite.Moved]]) and decides again, rather
   *  than writing its count over the other's. */
  def putIf(cinema: Cinema, expected: Long, state: ScrapeGuardState): VersionedWrite

  final def get(cinema: Cinema): Option[ScrapeGuardState] = read(cinema).map(_.value)
}

/** The states as `MongoScrapeGuardLedger` would hold them: each written as its document to BSON and read back. */
final class InMemoryScrapeGuardLedger extends ScrapeGuardLedger {
  private val byCinema = new tools.concurrent.AtomicState(Map.empty[String, Versioned[ScrapeGuardState]])

  def read(cinema: Cinema): Option[Versioned[ScrapeGuardState]] =
    Some(byCinema.get.getOrElse(cinema.displayName, Versioned(ScrapeGuardState.Fresh, 0L)))

  def putIf(cinema: Cinema, expected: Long, state: ScrapeGuardState): VersionedWrite =
    byCinema.modify { rows =>
      if (rows.get(cinema.displayName).fold(0L)(_.version) != expected) (rows, VersionedWrite.Moved)
      else (rows.updated(cinema.displayName,
        Versioned(tools.BsonRoundTrip.via(ScrapeGuardState.encode, ScrapeGuardState.decode)(state), expected + 1)), VersionedWrite.Landed)
    }
}
