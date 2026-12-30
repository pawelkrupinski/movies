package services.movies

import models.{ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.FixtureTestWiring

/** The recorded Poznań corpus cut over to the identity projection, as [[IdentityCutoverEndToEndSpec]] and
 *  [[IdentityCutoverTakeChangesEndToEndSpec]] boot it: each written projection's change list kept as the take-change
 *  counter is handed it. */
final class CutOverWiring extends FixtureTestWiring("08-06-2026") {
  /** Each written projection's change list, as the take-change counter is handed it. */
  val told = new java.util.concurrent.ConcurrentLinkedQueue[services.identity.TakeChange]()
  override def takeChangesTold: Seq[services.identity.TakeChange] => Unit = changes => { changes.foreach(told.add); () }
  def drainTold(): Seq[services.identity.TakeChange] = Iterator.continually(told.poll()).takeWhile(_ != null).toSeq
}

/**
 * The take-change counter over the recorded Poznań corpus cut over to the identity projection, from its own boot
 * ([[IdentityCutoverEndToEndSpec]] holds the projection's other properties over a boot of its own). Tagged
 * [[CorpusReplay]] and run by name (build.sbt `e2eTakeChanges`) on `e2e (recorded)`: in one suite with the cut-over spec its
 * boot ran after that spec's, ~600 s of `e2e (rest)`'s ~650 s sbt step (Main runs 52789878639, 52798445479).
 */
@CorpusReplay
class IdentityCutoverTakeChangesEndToEndSpec extends AnyFlatSpec with Matchers with StopsItsWirings {

  // The take-change counter reads the projections' change lists: over the recorded corpus, from
  // the boot through the projections that settle it, each tick's change list is exactly the listings whose stored film's
  // TMDB film it moved, or that it placed on a film first — nothing missed, nothing told twice.
  "Poland's identity projection" should "tell, each projection, exactly the takes it moved on the site" in {
    val w = stoppedAfterAll(new CutOverWiring)
    // a listing's state on the site: on no stored film (None), or on one of this TMDB film (or none)
    var before = Map.empty[ListingKey, Option[TmdbId]]   // the boot's projection starts from no stored film
    var told   = 0
    (Iterator.single(() => w.bootCutover()) ++ Iterator.continually(() => w.projectIdentity())).take(5).zipWithIndex.foreach { case (project, n) =>
      w.drainTold()
      project()
      val (after, clusterOf) = services.identity.ProjectionPlacements.of(w.identityProjection, w.filmIdCounterStore)
      // the boot runs more than one projection (the model's batches ask for them): what each told is chained per listing
      val changes = w.drainTold()
      val chained = changes.groupBy(_.listing).map { case (listing, cs) =>
        listing -> cs.foldLeft(before.get(listing)) { (state, c) =>
          val from = if c.moved then Some(c.before) else None
          withClue(s"projection ${n + 1}, ${ListingKey.serialised(listing)}: $c told from $state: ")(from shouldBe state)
          if !c.moved then withClue(s"$c: ")(c.joined shouldBe clusterOf.getOrElse(listing, Set.empty).exists(m => m != listing && before.contains(m)))
          Some(c.after)
        }
      }
      after.foreach { case (listing, now) =>
        withClue(s"projection ${n + 1}, ${ListingKey.serialised(listing)}: ")(chained.getOrElse(listing, before.get(listing)) shouldBe Some(now))
      }
      before = after; told += changes.size
    }
    told should be > 0   // the boot decided every listing
  }
}
