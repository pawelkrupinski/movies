package services.identity.agreement

import services.identity.ModelResolution
import models.{Helios, KinoMuza, KinoPalacowe, Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.Question
import ratchets.testsupport.ThePoint.thePoint

/** A cluster's last settled take stands while its take waits ([[StandingTakes]]): served in the waiting take's place,
 *  typed by the hold, while that take takes no film or another film over the same listings — no film with none settled
 *  (R1) — however long it waits, and the hold ends once nothing is waited on. */
class StandingTakesSpec extends AnyFlatSpec with Matchers {
  import FilmTable.listing

  private val (muza, multikino) = (listing(KinoMuza, "Klondike", year = Some(2022)), listing(Multikino, "Klondike", year = Some(2022)))
  private val record            = Question.Record(TmdbId(913760))
  private val helios            = listing(Helios, "Klondike", year = Some(2022))

  private def took(film: Option[Int], listings: Listing*) =
    ResolverDecision(listings.map(_.key), film.map(TmdbId(_)), 0.9, ResolverDecision.Basis.Agreed, Nil)()

  /** One apply: `model` keyed "7", taken as `take`, served by `standing` while the cluster waits on `waits`. */
  private def served(standing: StandingTakes, model: ResolverDecision, take: ResolverDecision, waits: Set[Question] = Set.empty) = {
    val pass = new AgreementPass(1L, 1)
    pass.keys.put(model, "7")
    val got = standing.served(ModelResolution.of(model), Seq(take), pass, (_, _) => waits).head
    (got, pass)
  }

  /** One apply of clusters "7" and "8" (`decisions`, in that order), cluster 7 waiting on `waits`. */
  private def servedTwo(standing: StandingTakes, decisions: Seq[ResolverDecision], waits: Set[Question]) = {
    val pass = new AgreementPass(1L, 1)
    decisions.zip(Seq("7", "8")).foreach { case (d, id) => pass.keys.put(d, id) }
    standing.served(ModelResolution.of(decisions*), decisions, pass, (id, _) => if id == "7" then waits else Set.empty)
  }

  "A cluster whose take waits and takes no film" should "be served its last settled take over the same listings, keyed as its cluster" in {
    val standing = new StandingTakes
    val model    = took(None, muza, multikino)
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, model, agreed)._1 shouldBe agreed
    val waiting  = took(None, muza, multikino)
    val (got, pass) = served(standing, waiting, waiting, Set(record))
    thePoint {
      got shouldBe theSameInstanceAs (agreed)
      pass.keys.get(agreed) shouldBe "7"
      standing.holdOf("7", agreed.members).map(_.waits) shouldBe Some(Set(record))
      served(standing, waiting, waiting)._1 shouldBe theSameInstanceAs (waiting)
      standing.holdOf("7", agreed.members) shouldBe None
    }
  }

  "A take" should "stand while it takes the film its cluster last settled on, and not another, nor in a cluster settled on none" in {
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, agreed, agreed)
    thePoint {
      (standing.stands("7", took(Some(913760), muza)), standing.stands("7", took(Some(1), muza)), standing.stands("8", agreed)) shouldBe ((true, false, false))
    }
  }

  // The owner, 2026-12-05 ("hold only the blanking writes, per cluster"): a worker that starts holds no settled take, so
  // the projection must know which clusters have settled since -- until one has, its waiting take's no film is no write
  "A cluster" should "be settled since boot once served a take with nothing open, and only while it is live" in {
    val standing = new StandingTakes
    val waiting  = took(None, muza, multikino)
    served(standing, waiting, waiting, Set(record))
    standing.settledSinceBoot("7") shouldBe false
    served(standing, waiting, waiting)                    // settled on no film: a settled take all the same
    standing.settledSinceBoot("7") shouldBe true
    served(standing, waiting, waiting, Set(record))       // waiting again after it settled: settled since boot still
    standing.settledSinceBoot("7") shouldBe true
    val pass = new AgreementPass(1L, 1)                   // an apply no longer holding cluster 7
    standing.served(ModelResolution.of(), Nil, pass, (_, _) => Set.empty)
    thePoint {
      standing.settledSinceBoot("7") shouldBe false
      new StandingTakes().settledSinceBoot("7") shouldBe false // a restart: nothing settled yet
    }
  }

  // R1 (the owner, 2026-12-04): the hold has no bound -- every wait ends as its questions are answered or given up on,
  // and past a bound R1 could serve only no film
  it should "stand however long the take waits, until its wait ends" in {
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, agreed, agreed)
    val waiting  = took(None, muza, multikino)
    (1 to 1000).foreach(_ => served(standing, waiting, waiting, Set(record))._1 shouldBe theSameInstanceAs (agreed))
    served(standing, waiting, waiting)._1 shouldBe theSameInstanceAs (waiting)
  }

  // R1, no temporary wrong resolves (the owner, 2026-12-04: "keep the last good take or show none"): a take that waits
  // serves no film it found while its answers are missing
  "A cluster whose take waits and takes a film" should "be served its last settled take, or no film when it has none" in {
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, agreed, agreed)
    val provisional = took(Some(1), muza, multikino)
    served(standing, provisional, provisional, Set(record))._1 shouldBe theSameInstanceAs (agreed)
    served(standing, agreed, agreed, Set(record))._1 shouldBe theSameInstanceAs (agreed)   // its own film waits as it stands
    val fresh       = new StandingTakes
    val (none, pass) = served(fresh, provisional, provisional, Set(record))
    thePoint {
      (none.film, none.fallback, none.members) shouldBe ((None, None, provisional.members))
      pass.keys.get(none) shouldBe "7"
      served(fresh, provisional, provisional)._1 shouldBe theSameInstanceAs (provisional)   // its wait ended: decided
    }
  }

  // the owner, 2026-12-05: "keep current take for everyone including new one until it changes" -- a listing joining a
  // settled cluster showed every listing in it no film until the agreement settled again, and then the same film
  // (es "Cars: 20 aniversario" across the Abc venues, pl "Pojedynek" when a Helios listing joined)
  "A settled cluster a listing joins" should "serve its take to every listing, the newcomer included, until it settles" in {
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, agreed, agreed)
    val waiting  = took(None, muza, multikino, helios)
    val (got, pass) = served(standing, waiting, waiting, Set(record))
    (got.film, got.members) shouldBe ((Some(TmdbId(913760)), waiting.members))
    pass.keys.get(got) shouldBe "7"
    standing.holdOf("7", waiting.members).map(_.waits) shouldBe Some(Set(record))
    served(standing, waiting, waiting, Set(record))._1 shouldBe theSameInstanceAs (got)   // the same take, apply after apply
    val provisional = took(Some(1), muza, multikino, helios)
    served(standing, provisional, provisional, Set(record))._1 shouldBe theSameInstanceAs (got)   // R1: no film found meanwhile
    val settled  = took(Some(913760), muza, multikino, helios)
    thePoint {
      served(standing, settled, settled)._1 shouldBe theSameInstanceAs (settled)
    }
  }

  it should "change every listing once, straight to the take it settles on" in {
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, agreed, agreed)
    val waiting  = took(None, muza, multikino, helios)
    served(standing, waiting, waiting, Set(record))._1.film shouldBe Some(TmdbId(913760))
    val other    = took(Some(2), muza, multikino, helios)
    thePoint {
      served(standing, other, other)._1 shouldBe theSameInstanceAs (other)
      standing.holdOf("7", other.members) shouldBe None
    }
  }

  // R1: a joiner another cluster serves another film is never served this one's meanwhile
  it should "hold nothing when a joiner is served another film settled in another cluster" in {
    val standing = new StandingTakes
    val palacowe = listing(KinoPalacowe, "Klondike", year = Some(2022))
    val (ours, theirs) = (took(Some(913760), muza, multikino), took(Some(2), helios, palacowe))
    def apply(decisions: ResolverDecision*)(waits: Set[Question]) = servedTwo(standing, decisions, waits)
    apply(ours, theirs)(Set.empty)
    val (grown, left) = (took(None, muza, multikino, helios), took(Some(2), palacowe))
    val got = apply(grown, left)(Set(record)).head
    (got.film, got.members) shouldBe ((None, grown.members))
  }

  "A cluster a listing left" should "be served its take as it stands, nothing held" in {
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, agreed, agreed)
    val reshaped = took(None, muza)
    served(standing, reshaped, reshaped, Set(record))._1 shouldBe theSameInstanceAs (reshaped)
    standing.holdOf("7", reshaped.members) shouldBe None
  }

  // DE "SPIONE UNTER UNS" (Identity takes #750, seed 64): a listing left the cluster settled on 1422031, its take waited on
  // the same film, and the listings left in it were served none in between -- 1422031 -> none -> 1422031
  it should "keep serving the film it settled on while the take waits on that same film" in {
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, agreed, agreed)
    val reshaped = took(Some(913760), muza)
    served(standing, reshaped, reshaped, Set(record))._1 shouldBe theSameInstanceAs (reshaped)
    served(standing, took(Some(1), muza), took(Some(1), muza), Set(record))._1.film shouldBe None   // another film: nothing stands
  }

  // prod UK 2026-12-06 (build 17b6e9f): "The Hunger Games: Sunrise on the Reaping" settled on 1300968 over 738 listings; in one
  // scrape Piccadilly Leicester's listing left and Northampton Filmhouse's joined, the take waited on the joiner's answers
  // still on 1300968, and the cluster was served no film -- a worker settled since boot writes that none, so 584 listings
  // went 1300968 -> none -> 1300968 (back 2.5 h later); six such films that evening, 1714 listings, 1743 of 2206 UK reversals
  // in 14 days. A leaver and a joiner at once is the leaver's case and the joiner's case together: the film stands.
  it should "keep serving the film it settled on while a listing joins as another leaves, the take waiting on that same film" in {
    val standing = new StandingTakes
    val agreed   = took(Some(913760), muza, multikino)
    served(standing, agreed, agreed)
    val reshaped = took(Some(913760), muza, helios)
    served(standing, reshaped, reshaped, Set(record))._1 shouldBe theSameInstanceAs (reshaped)
    standing.holdOf("7", reshaped.members) shouldBe None
    served(standing, took(Some(1), muza, helios), took(Some(1), muza, helios), Set(record))._1.film shouldBe None   // another film: nothing stands
  }

  // R1 still: the joiner another cluster serves another film settled is never served this one's, a listing having left or not
  it should "serve no film when the joiner is served another film settled in another cluster" in {
    val standing = new StandingTakes
    val palacowe = listing(KinoPalacowe, "Klondike", year = Some(2022))
    def apply(decisions: ResolverDecision*)(waits: Set[Question]) = servedTwo(standing, decisions, waits)
    apply(took(Some(913760), muza, multikino), took(Some(2), helios, palacowe))(Set.empty)
    val reshaped = took(Some(913760), muza, helios)
    apply(reshaped, took(Some(2), palacowe))(Set(record)).head.film shouldBe None
  }
}
