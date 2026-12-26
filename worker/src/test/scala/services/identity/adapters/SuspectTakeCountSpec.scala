package services.identity
package adapters

import services.identity.agreement.SuspectTakes

import services.identityprojection.{PrefetchedRecords, SuspectTakeCount}
import models.{KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.SuspectTakes.Signal
import services.identity.measures.{Film, Listing, Resolution, ResolverDecision}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit}
import tools.ThePoint.thePoint

/** The live resolve's suspect-take count ([[SuspectTakeCount]]): billings per signal, an agreed film's record read from
 *  the store, a listing as its venue's page states it. */
class SuspectTakeCountSpec extends AnyFlatSpec with Matchers {

  private def listing(title: String, venue: models.Cinema = KinoMuza) =
    Listing(venue, models.ListingKey.Published(venue.displayName, title, None, Nil), title, title, title, None, Nil, None, None, None)
  private def decision(l: Seq[Listing], film: Int, basis: ResolverDecision.Basis = ResolverDecision.Basis.OwnMatch) =
    ResolverDecision(l.map(_.key), Some(TmdbId(film)), 0.9, basis, Nil)()

  "the count" should "report every signal, counting each suspect billing once however many venues bill it" in {
    val fragment = Seq(listing("Giorgia Fumo - OUT OF OFFICE"), listing("Giorgia Fumo - OUT OF OFFICE", models.Helios))
    val old      = listing("Michael")
    val current  = Seq(listing("Michael", models.Helios), listing("Michael", models.Multikino))
    val films    = Map(TmdbId(1) -> Film("Out of Office", year = Some(2022)), TmdbId(3) -> Film("Michael", year = Some(2026)))
    // the 1924 "Michael" is an agreed film: the model never decided it, its record is the store's
    val stored   = Map(TmdbId(2) -> Film("Michael", year = Some(1924)))
    val resolution = resolutionOf(Seq(decision(fragment, 1), decision(Seq(old), 2, ResolverDecision.Basis.Agreed), decision(current, 3)), films)
    var reported = Map.empty[Signal, Int]
    count(NoFilmLookups, ids => stored.view.filterKeys(ids.contains).toMap, counts => reported = counts)(resolution, fragment ++ (old +: current))
    reported shouldBe Signal.values.map(_ -> 0).toMap ++ Map(Signal.Fragment -> 1, Signal.Era -> 1)
  }

  it should "leave out a suspect a judgement judges, and count the billings taken as a film judged wrong apart" in {
    val fumo   = listing("Giorgia Fumo - OUT OF OFFICE")
    val other  = listing("Lorenzo Fumo - OUT OF OFFICE")
    val lalka  = listing("Lalka")
    val films  = Map(TmdbId(1) -> Film("Out of Office", year = Some(2022)), TmdbId(2) -> Film("Lalka", year = Some(2026)))
    val judged = new TakeJudgements.Index(Seq(
      TakeJudgements.Judgement("pl", "*", "Giorgia  Fumo - OUT OF OFFICE", "tmdb:1", right = true),
      TakeJudgements.Judgement("pl", KinoMuza.displayName, "Lalka", "tmdb:2", right = false)))
    var reported = Map.empty[Signal, Int]
    var wrong    = -1
    count(NoFilmLookups, _ => Map.empty, counts => reported = counts, judgements = judged, reportWrong = n => wrong = n)(
      resolutionOf(Seq(decision(Seq(fumo), 1), decision(Seq(other), 1), decision(Seq(lalka), 2)), films), Seq(fumo, other, lalka))
    reported(Signal.Fragment) shouldBe 1 // Lorenzo's, which no judgement judges
    wrong shouldBe 1
  }

  "the worker's bundled judgements" should "be the checked-in judgements file's, by country" in {
    modules.wiring.BundledJudgements.index("pl").size should be > 0
    modules.wiring.BundledJudgements.index("xx").size shouldBe 0
  }

  "the count" should "name the billings, the most venues first, at most a bounded number" in {
    val take = (raw: String, venue: models.Cinema) =>
      SuspectTakes.Take(listing(raw, venue), "tmdb:1", Some(TmdbId(1)), Film("Out of Office", year = Some(2022)),
        decision(Seq(listing(raw, venue)), 1))
    val found = Seq(take("A", KinoMuza) -> "fragment: x", take("B", KinoMuza) -> "era: y", take("B", models.Helios) -> "era: y")
    SuspectTakeCount.named(found) shouldBe Seq("B → tmdb:1 Out of Office (2022) [2 venue(s)]: era: y",
      "A → tmdb:1 Out of Office (2022) [1 venue(s)]: fragment: x")
    SuspectTakeCount.named((1 to 60).map(i => take(s"T$i", KinoMuza) -> "x")).size shouldBe SuspectTakeCount.Named
  }

  it should "read a listing's running time from its venue's page" in {
    val short = listing("Herr der Ringe")
    val page  = PagedLookups.everywhere(NoFilmLookups)(_ => Some(DetailFacts(None, Nil, Some(263), None)))
    var reported = Map.empty[Signal, Int]
    count(page, _ => Map.empty, counts => reported = counts)(
      resolutionOf(Seq(decision(Seq(short), 1)), Map(TmdbId(1) -> Film("Herr der Ringe", year = Some(2025), runtime = Some(14)))),
      Seq(short))
    reported(Signal.Runtime) shouldBe 1
  }

  it should "read the agreed films' records in one batch, not one read per film" in {
    val listings = (1 to 3).map(i => listing(s"Film $i"))
    val agreed   = listings.zipWithIndex.map { case (l, i) => decision(Seq(l), 101 + i, ResolverDecision.Basis.Agreed) }
    val asked    = scala.collection.mutable.ListBuffer.empty[Seq[Int]]
    count(NoFilmLookups, ids => { asked += ids.map(_.value); Map.empty }, _ => ())(resolutionOf(agreed, Map.empty), listings)
    asked.toSeq shouldBe Seq(Seq(101, 102, 103))
  }

  "a store's records" should "be read in one prefetch of every film asked for, and let go once read" in {
    val calls  = scala.collection.mutable.ListBuffer.empty[String]
    val store  = new PagelessLookups {
      private var held = Set.empty[Int]
      override def candidates(q: CandidateQuery): Answer[Seq[Hit]] = Answer.Known(Nil)
      override def prefetch(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Unit = {
        calls += s"prefetch ${films.mkString(",")}"; held = films.toSet.map(_.value)
      }
      override def prefetchAnswered(): Unit = { calls += "answered"; held = Set.empty }
      // a film the prefetch did not hold is a read of its own
      override def film(id: TmdbId): Answer[Option[Film]] = {
        if (!held(id.value)) calls += s"read $id"
        Answer.Known(Option.when(id != TmdbId(2))(Film(s"film $id")))
      }
    }
    PrefetchedRecords.of(store)(Seq(TmdbId(1), TmdbId(2), TmdbId(3))).keySet shouldBe Set(TmdbId(1), TmdbId(3))
    calls.toSeq shouldBe Seq("prefetch 1,2,3", "answered")
  }

  "a submitted count" should "run on its runner, not the projection's thread, counting only the latest submission waiting" in {
    val queued   = scala.collection.mutable.Queue.empty[Runnable]
    val reported = scala.collection.mutable.ListBuffer.empty[Map[Signal, Int]]
    val counter  = count(NoFilmLookups, _ => Map.empty, reported += _, runner = queued.enqueue(_))
    val (a, b)   = (listing("Giorgia Fumo - OUT OF OFFICE"), listing("Lalka"))
    val films    = Map(TmdbId(1) -> Film("Out of Office", year = Some(2022)), TmdbId(2) -> Film("Lalka", year = Some(2026)))
    counter.submit(resolutionOf(Seq(decision(Seq(b), 2)), films), Seq(b))
    counter.submit(resolutionOf(Seq(decision(Seq(a), 1)), films), Seq(a))
    reported shouldBe empty
    queued.size shouldBe 1
    queued.dequeue().run()
    thePoint {
      reported.toSeq.map(_(Signal.Fragment)) shouldBe Seq(1)
    }
  }

  it should "log its counts as fields, under the id of the projection that submitted it, though another thread counts" in {
    val queued  = scala.collection.mutable.Queue.empty[Runnable]
    val counter = count(NoFilmLookups, _ => Map.empty, _ => (), runner = queued.enqueue(_))
    val a       = listing("Giorgia Fumo - OUT OF OFFICE")
    tools.LogFields.within("projection_id" -> "tick-7")(
      counter.submit(resolutionOf(Seq(decision(Seq(a), 1)), Map(TmdbId(1) -> Film("Out of Office", year = Some(2022)))), Seq(a)))
    val events = tools.LogCapture.thisThread(classOf[SuspectTakeCount].getName)(queued.dequeue().run())
      .filter(_.getFormattedMessage.startsWith("identity suspect takes: counted"))
    events should have size 1
    events.head.getFormattedMessage should include("1 suspect billing(s) (fragment 1)")
    events.head.getMDCPropertyMap.get("projection_id") shouldBe "tick-7"
    val fields = scala.jdk.CollectionConverters.ListHasAsScala(events.head.getKeyValuePairs).asScala.map(p => p.key -> (p.value: Any)).toMap
    thePoint {
      fields("suspected") shouldBe 1
      fields("suspect_fragment") shouldBe 1
      fields("suspect_era") shouldBe 0
    }
  }

  "a take's ids" should "be as a judgement names them: TMDB's, IMDb's where it has a number, a fallback's, each agreeing family's" in {
    val l      = listing("Lalka")
    def take(imdbNumber: Int, agreed: Map[String, String]) = SuspectTakes.Take(l, "tmdb:2", Some(TmdbId(2)), Film("Lalka", imdbNumber = imdbNumber),
      ResolverDecision(Seq(l.key), Some(TmdbId(2)), 0.9, ResolverDecision.Basis.Agreed, Nil, agreed = agreed)())
    SuspectTakeCount.idsOf(take(1160419, Map("wiki" -> "Q1", "imdb" -> "tt2"))) shouldBe Set("tmdb:2", "imdb:tt1160419", "wikidata:Q1", "imdb:tt2")
    SuspectTakeCount.idsOf(take(0, Map.empty)) shouldBe Set("tmdb:2")
    SuspectTakeCount.idsOf(take(5, Map.empty)) shouldBe Set("tmdb:2", "imdb:tt0000005")
  }

  "the billings named" should "give a take with no year a question mark, and join its distinct reasons" in {
    val l    = listing("A")
    def take(venue: models.Cinema) = SuspectTakes.Take(listing("A", venue), "tmdb:1", Some(TmdbId(1)), Film("Out of Office"),
      decision(Seq(l), 1))
    SuspectTakeCount.named(Seq(take(KinoMuza) -> "era: y", take(models.Helios) -> "fragment: x", take(models.Multikino) -> "era: y")) shouldBe
      Seq("A → tmdb:1 Out of Office (?) [3 venue(s)]: era: y; fragment: x")
  }

  "a count" should "ask for no records when the model decided every film, and log its billings only when there are some" in {
    var asked = 0
    val (l, resolution) = lalkaTaken
    val loggerName = classOf[SuspectTakeCount].getName
    def logged(listings: Seq[Listing], resolved: Resolution) = tools.LogCapture.capture(loggerName, Some(ch.qos.logback.classic.Level.INFO))(
      count(NoFilmLookups, _ => { asked += 1; Map.empty }, _ => ())(resolved, listings)).map(_.getFormattedMessage)
    logged(Seq(l), resolution).map(_.takeWhile(_ != '(')) shouldBe Seq("identity suspect takes: counted 0 suspect billing")
    asked shouldBe 0
    val fumo  = listing("Giorgia Fumo - OUT OF OFFICE")
    val fumos = resolutionOf(Seq(decision(Seq(fumo), 1)), Map(TmdbId(1) -> Film("Out of Office", year = Some(2022))))
    logged(Seq(fumo), fumos).map(_.takeWhile(_ != ':')) shouldBe Seq("identity suspect takes", "identity suspect takes")
    logged(Seq(fumo), fumos).last should startWith("identity suspect takes: billings (1 unjudged suspect, 0 judged wrong named)")
  }

  it should "log the billings judged wrong beside the suspect ones, under its own name when it fails or is pressed" in {
    val fumo   = listing("Giorgia Fumo - OUT OF OFFICE")
    val judged = new TakeJudgements.Index(Seq(TakeJudgements.Judgement("pl", KinoMuza.displayName, "Giorgia Fumo - OUT OF OFFICE", "tmdb:1", right = false)))
    val loggerName = classOf[SuspectTakeCount].getName
    val lines = tools.LogCapture.capture(loggerName, Some(ch.qos.logback.classic.Level.INFO))(
      count(NoFilmLookups, _ => Map.empty, _ => (), judgements = judged)(
        resolutionOf(Seq(decision(Seq(fumo), 1)), Map(TmdbId(1) -> Film("Out of Office", year = Some(2022)))), Seq(fumo))).map(_.getFormattedMessage)
    lines.last shouldBe "identity suspect takes: billings (0 unjudged suspect, 1 judged wrong named)"
    val pressed = tools.LogCapture.capture(loggerName, Some(ch.qos.logback.classic.Level.INFO))(
      count(NoFilmLookups, _ => Map.empty, _ => (), pressed = () => true).submit(resolutionOf(Nil, Map.empty), Nil)).map(_.getFormattedMessage)
    pressed shouldBe Seq("identity suspect takes: not counted, the heap is near its limit; the next projection of the corpus counts")
  }

  /** One listing of "Lalka", and the resolution giving it the 2026 film. */
  private def lalkaTaken: (Listing, Resolution) = {
    val l = listing("Lalka")
    (l, resolutionOf(Seq(decision(Seq(l), 2)), Map(TmdbId(2) -> Film("Lalka", year = Some(2026)))))
  }

  it should "count the decisions and listings last counted over only once" in {
    var counted = 0
    val counter = count(NoFilmLookups, _ => Map.empty, _ => counted += 1)
    val (l, resolution) = lalkaTaken
    counter.submit(resolution, Seq(l))
    counter.submit(resolution, Seq(l))
    counted shouldBe 1
    counter.submit(resolution, Seq(l, listing("Lalka", models.Helios)))
    thePoint {
      counted shouldBe 2
    }
  }

  it should "count nothing while the heap is pressed, and count on the next submission once it is not" in {
    var counted = 0
    var pressed = true
    val counter = count(NoFilmLookups, _ => Map.empty, _ => counted += 1, pressed = () => pressed)
    val (l, resolution) = lalkaTaken
    counter.submit(resolution, Seq(l))
    counted shouldBe 0
    pressed = false
    counter.submit(resolution, Seq(l))
    thePoint {
      counted shouldBe 1
    }
  }

  private def count(venues: IdentityLookups, records: Seq[TmdbId] => Map[TmdbId, Film], report: Map[Signal, Int] => Unit,
                    runner: java.util.concurrent.Executor = _.run(), pressed: () => Boolean = () => false,
                    judgements: TakeJudgements.Index = TakeJudgements.Index.Empty, reportWrong: Int => Unit = _ => ()) =
    new SuspectTakeCount(venues, records, tools.SpecClock.Pinned, java.time.ZoneOffset.UTC, report, runner, pressed, judgements, reportWrong)

  private def resolutionOf(decisions: Seq[ResolverDecision], films: Map[TmdbId, Film]): Resolution =
    Resolution(decisions, decisions.map(_.members.size).sum, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, films)
}
