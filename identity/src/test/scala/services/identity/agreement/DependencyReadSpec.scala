package services.identity.agreement

import services.identity.{FilmTable, IdentityCalibration, IdentityLookups}
import services.identity.measures.Listing
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, CandidateQuery, Dependency, DetailFacts, Hit, ProseWords, Question, VoterFamily}
import models.{KinoMuza, ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import scala.collection.mutable
import tools.ThePoint.thePoint

/** One digest, one reader (docs/design/identity-no-drift.md, "One dependency index"): every kind of dependency a receipt
 *  records is recorded in the form a re-read compares it in, so a receipt read again over unchanged inputs stands — and
 *  one whose input moved stands no more, for that dependency alone. The year once recorded as its bare text and compared
 *  as `Known(<year>)` never stood a re-read (9627359ec): this holds every kind to it at once. */
class DependencyReadSpec extends AnyFlatSpec with Matchers {
  private val film    = 913760
  private val query   = CandidateQuery.Title("lalka")
  private val listing = FilmTable.listing(KinoMuza, "Lalka", year = Some(2025))

  /** Every input a dependency reads, each one movable on its own. */
  private final class World {
    var record   = Option(Film("Lalka", year = Some(2025)))
    var release  = Option(java.time.LocalDate.of(2025, 11, 7))
    var cast     = Option(Seq("Kamila Urzędowska"))
    var overview = Option(ProseWords.ofDescription(Seq("Warsaw, 1878.")))
    var hits     = Seq(Hit(TmdbId(film), "Lalka", None, Some(2025), 1.0))
    var page     = Option(DetailFacts(Some(2025), Seq("Maciej Kawulski"), Some(150), None))
    var family   = Map("tt1" -> SourceRecord(Film("Lalka", year = Some(2025)), Map("imdb" -> "tt1")))
    var titled   = Seq(SourceHit("tt1", "Lalka", None, Some(2025)))
    var tried    = Set.empty[Question]
    val tmdb: IdentityLookups = new IdentityLookups {
      def hasDetail(l: Listing): Boolean                                       = false
      def detail(l: Listing): Answer[Option[DetailFacts]]                      = Answer.Known(None)
      def candidates(q: CandidateQuery): Answer[Seq[Hit]]                      = Answer.Known(hits)
      def film(id: TmdbId): Answer[Option[Film]]                 = Answer.Known(record)
      override def releaseDay(id: TmdbId): Answer[Option[java.time.LocalDate]]    = Answer.Known(release)
      override def cast(id: TmdbId): Answer[Option[Seq[String]]]                  = Answer.Known(World.this.cast)
      override def overview(id: TmdbId): Answer[Option[ProseWords]]               = Answer.Known(World.this.overview)
    }
    val venues: IdentityLookups = new IdentityLookups {
      def hasDetail(l: Listing): Boolean                       = true
      def detail(l: Listing): Answer[Option[DetailFacts]]      = page.fold[Answer[Option[DetailFacts]]](Answer.Unknown)(p => Answer.Known(Some(p)))
      def candidates(q: CandidateQuery): Answer[Seq[Hit]]      = Answer.Known(Nil)
      def film(id: TmdbId): Answer[Option[Film]] = Answer.Known(None)
    }
    val answers: FamilyAnswers = new FamilyAnswers {
      val family: VoterFamily = VoterFamily.Imdb
      def titled(text: String): Answer[Seq[SourceHit]]     = Answer.Known(World.this.titled)
      def directedBy(name: String): Answer[Seq[SourceHit]] = Answer.Known(Nil)
      def record(id: String): Answer[Option[SourceRecord]] = World.this.family.get(id).fold[Answer[Option[SourceRecord]]](Answer.Unknown)(r => Answer.Known(Some(r)))
    }
    val stage = AgreementStageFixture(Map(VoterFamily.Imdb -> answers), venues, SingleCountryNormalizer.titleNormalizer, IdentityCalibration.resolver,
      tmdbOf = _ => Answer.Known(None), new InMemoryAgreementVerdicts, clock = _root_.tools.SpecClock.Pinned, tmdb = Some(tmdb),
      attempted = q => tried(q))
    stage.pipeline.evidence.yearNow = 2026
    val listingOf: ListingKey => Option[Listing] = Map(listing.key -> listing).get

    /** A receipt of every kind, recorded as the stage records each: its lookups as a decision reads them in rounds
     *  ([[HeldLookups]]), a family's answers through [[AgreementEvidence.recording]], the year and an attempt through the
     *  one reader. */
    def recorded(): Map[Dependency, Long] = {
      val evidence = stage.pipeline.evidence
      // recorded in an apply of its own: its answers a snapshot of their own ([[AgreementSnapshot]])
      evidence.answering(evidence.snapshot())
      val reads = mutable.Map.from(HeldAnswers.rounds(KeySource.read(evidence)) { held =>
        val receipt = mutable.Map.empty[Dependency, Long]
        val tmdb    = new HeldLookups(held, Dependency.Via.Tmdb, receipt)
        tmdb.film(TmdbId(film)); tmdb.releaseDay(TmdbId(film)); tmdb.cast(TmdbId(film)); tmdb.overview(TmdbId(film)); tmdb.candidates(query)
        new HeldLookups(held, Dependency.Via.Venues, receipt).detail(listing)
        receipt.toMap
      }._1)
      val recording = AgreementEvidence.recording(answers, mutable.Set.empty, reads)
      recording.titled("Lalka"); recording.record("tt1"); recording.record("tt2")
      Seq[Dependency](Dependency.Year, Dependency.Attempted(Question.Record(TmdbId(film)))).foreach(read => stage.pipeline.evidence.readNow(read).foreach(reads(read) = _))
      reads.toMap
    }
    /** What of `receipt` reads otherwise at a later apply: its answers a snapshot of their own ([[AgreementSnapshot]]). */
    def moved(receipt: Map[Dependency, Long]): Set[Dependency] = {
      val later = stage.pipeline.evidence.snapshot()
      receipt.collect { case (read, digest) if !stage.pipeline.evidence.digestNow(read, listingOf, later).contains(digest) => read }.toSet
    }
  }

  private val kinds: Seq[(String, World => Unit, Dependency)] = Seq(
    ("a TMDB record", w => w.record = w.record.map(_.copy(year = Some(2024))), Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.FilmRecord(TmdbId(film)))),
    ("its release day", w => w.release = None, Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Release, Question.FilmRecord(TmdbId(film)))),
    ("its cast", w => w.cast = Some(Seq("Someone Else")), Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Cast, Question.FilmRecord(TmdbId(film)))),
    ("its descriptions", w => w.overview = None, Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Overview, Question.FilmRecord(TmdbId(film)))),
    ("a TMDB search", w => w.hits = Nil, Dependency.Lookup(Dependency.Via.Tmdb, Dependency.Aspect.Answer, Question.Candidate(query))),
    ("a venue page", w => w.page = None, Dependency.Lookup(Dependency.Via.Venues, Dependency.Aspect.Answer, Question.VenuePage(listing.key))),
    ("a family's search", w => w.titled = Nil, Dependency.Answer(Question.Family(VoterFamily.Imdb, "title|Lalka"))),
    ("a family's record", w => w.family = w.family.map { case (id, r) => id -> r.copy(crossIds = Map.empty) }, Dependency.Answer(Question.Family(VoterFamily.Imdb, "record|tt1"))),
    ("a family's record answered later", w => w.family += "tt2" -> w.family("tt1"), Dependency.Answer(Question.Family(VoterFamily.Imdb, "record|tt2"))),
    ("an attempt", w => w.tried += Question.Record(TmdbId(film)), Dependency.Attempted(Question.Record(TmdbId(film)))),
    ("the year", w => w.stage.pipeline.evidence.yearNow = 2027, Dependency.Year))

  "a receipt of every kind" should "stand when read again over the inputs it was recorded over" in {
    val w       = new World
    val receipt = w.recorded()
    thePoint {
      receipt.keySet shouldBe kinds.map(_._3).toSet
      w.moved(receipt) shouldBe empty
    }
  }

  kinds.foreach { case (what, move, read) =>
    it should s"stand no more for $what alone once it moves" in {
      val w       = new World
      val receipt = w.recorded()
      move(w)
      thePoint {
        w.moved(receipt) shouldBe Set(read)
        // and recorded afresh, it stands again: the form recorded is the form compared
        w.moved(w.recorded()) shouldBe empty
      }
    }
  }
}
