package scripts

import tools.ScratchDirectories
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.TakeChange
import services.identity.measures.ResolverDecision
import models.{ListingKey, TmdbId}
import tools.ProdFilm
import ratchets.testsupport.ThePoint.thePoint

/** The off-worker drift check joins each recorded listing to the film prod screened it as and names every one whose TMDB
 *  film a whole resolve takes otherwise — but not a listing prod screens in no slot, nor one the whole resolve left on a
 *  model gap, nor the listings of a slot the whole resolve splits. */
class IdentityLiveDriftSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  private def key(venue: String, title: String): ListingKey = ListingKey.Published(venue, title, None, Nil)
  private def decision(k: ListingKey, film: Option[Int], unanswered: Int = 0) =
    ResolverDecision(Seq(k), film.map(TmdbId(_)), 0.5, ResolverDecision.Basis.OwnMatch, Seq("why"), unanswered = unanswered)()

  private val muza   = key("Kino Muza", "Ojciec chrzestny")
  private val helios = key("Helios", "Rose")
  private val raices = key("Museum-Lichtspiele", "Raíces")
  private val gone   = key("Rialto", "Klondike")
  private val waits  = key("Kino Kijów", "Nowy film")
  private val unseen = key("Kino Pod Baranami", "Kos")
  private val split2 = key("Kino Muza", "Ojciec chrzestny 2D")
  private val live = Map("muza|oc" -> Some(238), "helios|rose" -> Some(1176962), "lichtspiele|raices" -> None,
    "rialto|klondike" -> Some(7), "kijow|nowy" -> Some(5), "muza|oc2" -> Some(240))
  private val whole = Map(
    muza -> decision(muza, Some(238)), helios -> decision(helios, Some(1712584)), raices -> decision(raices, Some(122769)),
    gone -> decision(gone, None), waits -> decision(waits, None, unanswered = 2), unseen -> decision(unseen, Some(9)),
    split2 -> decision(split2, Some(241)))
  private val listings = Seq(muza -> Seq("muza|oc"), helios -> Seq("helios|rose"), raices -> Seq("lichtspiele|raices"),
    gone -> Seq("rialto|klondike"), waits -> Seq("kijow|nowy"), unseen -> Seq("pod-baranami|kos"), split2 -> Seq("muza|oc2"))

  "compare" should "name each listing whose TMDB film the whole resolve takes otherwise, by what adopting it would do" in {
    val report = IdentityLiveDrift.compare(listings, live, whole, Set.empty)
    report.drifted.map(d => d.listing -> d.kind) should contain theSameElementsAs Seq(
      helios -> TakeChange.Kind.Changed.label, raices -> TakeChange.Kind.Gained.label, gone -> TakeChange.Kind.Lost.label,
      split2 -> TakeChange.Kind.Changed.label)
    report.unsettled shouldBe 1
    report.compared shouldBe 5
    report.listings shouldBe 7
  }

  // 2026-12-05..14: PL's nine "Szpony Świętego Mikołaja" listings, live on tmdb 27766, were "lost" every night: the whole
  // resolve's stage waited on an IMDb find the recording does not hold (tt0117549), and served no film while it did.
  it should "leave a listing the whole resolve's stage still waits on unsettled, whatever film it is served meanwhile" in {
    val report = IdentityLiveDrift.compare(listings, live, whole, waiting = Set(gone))
    report.drifted.map(_.listing) should contain theSameElementsAs Seq(helios, raices, split2)
    report.unsettled shouldBe 2
    report.compared shouldBe 4
  }

  it should "leave out a slot whose listings the whole resolve splits between films" in {
    val both = Seq(muza -> Seq("muza|oc"), split2 -> Seq("muza|oc"))
    val report = IdentityLiveDrift.compare(both, live, whole, Set.empty)
    report.compared shouldBe 0
    report.drifted shouldBe empty
  }

  it should "join a listing through its page's own slot first, else the venue's slot for its title" in {
    IdentityLiveDrift.compare(Seq(muza -> Seq("muza|oc#1f", "muza|oc")), live, whole, Set.empty).compared shouldBe 1
    IdentityLiveDrift.compare(Seq(helios -> Seq("helios|rose#2a", "helios|rose")), live + ("helios|rose#2a" -> Some(1712584)), whole, Set.empty)
      .drifted shouldBe empty
  }

  // 2026-11-14..15: ES's five mk2 "Pavarotti 90th – the Grand Tribute 26-27" listings, judged wrong as tmdb 1767032 on
  // 11-13 and withdrawn by prod's projection that day, held IdentityIncrementalDrift on as "gained" for days: the whole
  // resolve took the judged-wrong film and the check never withdrew it as the projection does.
  "asServed" should "withdraw a take a hand judgement calls wrong, as prod's projection serves it, and leave the others" in {
    val cadiz   = key("mk2 Bahía de Cádiz", "Pavarotti 90th – the Grand Tribute 26-27")
    val ingenio = key("mk2 El Ingenio", "Pavarotti 90th – the Grand Tribute 26-27")
    val resolved = services.identity.measures.Resolution(Seq(
      ResolverDecision(Seq(cadiz, ingenio), Some(TmdbId(1767032)), 0.99, ResolverDecision.Basis.OwnMatch, Seq("segment-top-hit"))(),
      decision(muza, Some(238))), 2, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map.empty)
    val judged = new services.identity.TakeJudgements.Index(Seq(
      services.identity.TakeJudgements.Judgement("es", "*", "Pavarotti 90th – the Grand Tribute 26-27", "tmdb:1767032", right = false)))
    val served = IdentityLiveDrift.asServed(resolved, judged)
    served(cadiz).film shouldBe None
    served(ingenio).basis shouldBe ResolverDecision.Basis.Withdrawn
    served(muza).film shouldBe Some(TmdbId(238))
    val slots = Seq(cadiz -> Seq("cadiz|pavarotti"), ingenio -> Seq("ingenio|pavarotti"), muza -> Seq("muza|oc"))
    val prod  = Map("cadiz|pavarotti" -> None, "ingenio|pavarotti" -> None, "muza|oc" -> Some(238))
    thePoint {
      IdentityLiveDrift.compare(slots, prod, served, Set.empty).drifted shouldBe empty
      IdentityLiveDrift.compare(slots, prod, resolved.decisionOf, Set.empty).drifted.map(_.kind).distinct shouldBe Seq(TakeChange.Kind.Gained.label)
    }
  }

  "liveBySlot" should "keep a slot only while one of prod's films names it" in {
    val films = Seq(ProdFilm("a", "rose|", Some(1176962), None, None, Set.empty, Seq("helios|rose", "muza|rose")),
      ProdFilm("b", "rose|2025", None, None, None, Set.empty, Seq("muza|rose")))
    IdentityLiveDrift.liveBySlot(films) shouldBe Map("helios|rose" -> Some(1176962))
  }

  "filedOf" should "refuse a --families capture that is not there, never read it as no answers filed" in {
    val missing = tempDirectory("live-drift").resolve("de.json.gz")
    IdentityLiveDrift.filedOf(Some(missing), models.Country.Germany) shouldBe Left(s"no --families capture at $missing")
    IdentityLiveDrift.filedOf(None, models.Country.Germany).map(_.isEmpty) shouldBe Right(true)
  }

  "parse" should "tell --families none apart from no --families at all" in {
    def asked(args: String*) = IdentityLiveDrift.commandLine.parse(args).map(IdentityLiveDrift.familiesAsked)
    asked("de", "--families", "none") shouldBe Right(Some(None))
    asked("de") shouldBe Right(None)
  }

  "Differences" should "name in the TSV's header what prod's inputs were and every input the whole side reads otherwise" in {
    val differences = IdentityLiveDrift.Differences(pins = 2, familyAnswers = 77132, acceptedListings = 1237,
      lookups = "9 TMDB answer(s), 2 whole document(s), 84 venue page(s)", capture = "de.json.gz")
    differences.header.head shouldBe "# inputs: prod's 2 pin(s), 77132 family answer(s), 1237 accepted listing(s) and 9 TMDB answer(s), " +
      "2 whole document(s), 84 venue page(s) as recorded, the capture de.json.gz beneath"
    differences.header.tail.map(_.takeWhile(_ != '—').stripPrefix("# differs: ").trim) shouldBe
      IdentityLiveDrift.Differences.Otherwise.map(_._1)
    (differences.json \ "differs" \ "stored verdicts").as[String] should include("keeps nothing")
  }

  "A drifted listing" should "wait on asks when prod's filed answers alone take it as prod does, and only then" in {
    val drift = IdentityLiveDrift.Drift(raices, "lichtspiele|raices", None, decision(raices, Some(122769)))
    drift.waitsOnAsks shouldBe false
    drift.copy(filedOnly = Some(decision(raices, None))).waitsOnAsks shouldBe true
    drift.copy(filedOnly = Some(decision(raices, Some(122769)))).waitsOnAsks shouldBe false
  }

  // The model's input beyond the listings billed (ListingRetention): what prod's worker kept, captured beside the corpus
  // (ProdRetained) and read back as its take-up resumes it -- every replay of a recording reads it so.
  "the model's input" should "hold a recorded listing whose showtimes ended while another venue bills its title, not once none does, and never hand it to the stage" in {
    import models.{CinemaMovie, Helios, Movie, Multikino, Showtime}
    val normalizer = services.movies.SingleCountryNormalizer.titleNormalizer
    def listings(byVenue: (models.Cinema, String)*) = services.identity.ModelRead.corpus(byVenue.map { case (cinema, title) =>
      cinema -> Seq(CinemaMovie(Movie(title), cinema, None, None, None, Nil, Nil, Seq(Showtime(java.time.LocalDateTime.of(2026, 10, 1, 18, 0), None))))
    }, normalizer)
    val root  = tempDirectory("prod-retained")
    val ended = listings(Multikino -> "Lalka")                                // Multikino's run ended: prod's worker kept it
    tools.ProdRetained.write(root, "pl", ended)
    val recorded = tools.ProdRetained.readFrom(root, "pl")
    recorded shouldBe ended                                                   // read back as written, its facts whole
    tools.ProdRetained.modelInput(listings(Helios -> "Lalka"), recorded, normalizer).map(_.key) should contain(ended.head.key)
    tools.ProdRetained.modelInput(listings(Helios -> "Matilda"), recorded, normalizer).map(_.key) should not contain ended.head.key
    // 2026-12-26..29, UK "The Gruffalo's Child & Stick Man": prod's stage read the sixteen Showcase listings and took 81684;
    // the check's read Tyneside's departed one beside them, took none, and called prod's take drift every night.
    val input = tools.ProdRetained.modelInput(listings(Helios -> "Lalka"), recorded, normalizer)
    IdentityLiveDrift.published(input).map(_.venue) shouldBe Seq(Helios.displayName)
  }
}
