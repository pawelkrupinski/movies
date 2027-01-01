package controllers

import clients.tools.FixtureFile
import models.{Country, ImdbId, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.Mode
import play.api.libs.json.Json
import play.api.test.Helpers.*
import play.api.test.{FakeRequest, Helpers}
import services.review.*
import tools.SpecTimeouts

import java.nio.file.Files
import java.time.{Clock, Instant, ZoneOffset}

class ReviewPagesSpec extends AnyFlatSpec with Matchers with tools.ScratchDirectories {
  import ReviewFixtures.*

  private val now   = Instant.parse("2026-10-06T10:00:00Z")
  private val clock = Clock.fixed(now, ZoneOffset.UTC)

  /** A review server's pages and its writes over one answers store and labels file, as the wiring builds them. */
  private final class ReviewServer(mode: Mode, answers: ReviewAnswers, labels: java.nio.file.Path, clock: Clock,
                                   tmdbPosters: Option[TmdbPosterLookup] = None, labelsFile: LabelsFile = LabelsFile.Writable) {
    private val sources: Map[Country, ReviewSource] = Map(Country.Poland -> ReviewFixtures.source(now))
    val pages  = new ReviewPages(Helpers.stubControllerComponents(), mode, sources, answers, labels, clock, tmdbPosters = tmdbPosters)
    val writes = new ReviewAnswerController(Helpers.stubControllerComponents(), mode, sources, answers, labels, clock, labelsFile)
    export pages.{agentJudged, digestMoved, matchable, queue, recent, tmdbPoster}
    export writes.{answer, exportLabels, history}
  }

  private def controller(mode: Mode, answers: ReviewAnswers = new ReviewAnswers(new InMemoryReviewAnswerStore),
                         labels: java.nio.file.Path = tempFile("labels", ".tsv"), clock: Clock = clock,
                         tmdbPosters: Option[TmdbPosterLookup] = None) =
    new ReviewServer(mode, answers, labels, clock, tmdbPosters)

  /** The queue's payload for the held decision's card, as the page hands it back to `answer`. */
  private def heldCard = cardsOf(ReviewFixtures.source(now), Seq(ReviewCluster.of(Country.Poland, heldDecision) -> None)).head.payload(ReviewPage.Queue)

  "every review page" should "404 in production" in {
    val prod = controller(Mode.Prod)
    Seq(prod.queue(None, 60, AnsweredCards.Hidden), prod.matchable(None, 0.5, None, 60, AnsweredCards.Hidden), prod.recent(None, 48, 60, AnsweredCards.Hidden), prod.history(),
      prod.exportLabels()).foreach(action => status(action(FakeRequest())) shouldBe NOT_FOUND)
    status(prod.answer()(FakeRequest().withBody(Json.obj()))) shouldBe NOT_FOUND
    status(controller(Mode.Prod, tmdbPosters = Some(howlsLookup)).tmdbPoster(4935, Some("pl"))(FakeRequest())) shouldBe NOT_FOUND
  }

  "the Agent-judged tab's old address" should "redirect to the tab keeping the country, and 404 in production" in {
    val moved = controller(Mode.Dev).digestMoved(Some("pl"))(FakeRequest())
    status(moved) shouldBe SEE_OTHER
    redirectLocation(moved).getOrElse("") should (include("agent-judged") and include("country=pl"))
    status(controller(Mode.Prod).digestMoved(None)(FakeRequest())) shouldBe NOT_FOUND
  }

  "an answer with no labels file configured" should "be kept, refused for the file with the fix named, and write nowhere" in {
    val labels  = tempDirectory("unconfigured").resolve("identity-judgements.tsv")
    val answers = new ReviewAnswers(new InMemoryReviewAnswerStore)
    val c = new ReviewServer(Mode.Dev, answers, labels, clock, labelsFile = LabelsFile.Unconfigured)
    val card = ReviewDigest.pending(Seq(LabelRow("pl", "Kino Opalenica", "Ruchomy zamek Hauru", "tmdb:4935", "right",
      "agent judged 2026-10-22 (test): x", judged = "2026-10-22")), Nil).head.payload
    val reply = contentAsJson(c.answer()(FakeRequest().withBody(Json.obj("card" -> card, "verdict" -> "right"))))
    (reply \ "exportError").as[String] should include("REVIEW_LABELS_FILE is not set")
    answers.history() should have size 1
    status(c.exportLabels()(FakeRequest())) shouldBe INTERNAL_SERVER_ERROR
    Files.exists(labels) shouldBe false
  }

  // TMDB's recorded answer for "Howl's Moving Castle" (4935): the poster a card shows when no stored read gives one
  private def howlsLookup = TmdbPosterLookupSpec.lookup

  "the Agent-judged tab" should "404 in production, and list the takes awaiting the user by country, each film named and its listing explained" in {
    val labels = tempDirectory("digest").resolve("identity-judgements.tsv")
    LabelsTsv.write(labels, Seq(LabelRow("pl", "Kino Opalenica", "Ruchomy zamek Hauru", "tmdb:4935", "right",
      "agent judged 2026-10-22 (test): Miyazaki's, the venue's year 2004", judged = "2026-10-22")))
    Files.writeString(ReviewDigest.candidatesPath(labels), ReviewDigest.CandidatesHeader +
      "\nde\tRaststätte\tLatcho Drom\ttmdb:1247239\tLatcho Drom - Good Road (2024)\t2026-10-23\tlooks wrong: a 19′ short\n")
    status(controller(Mode.Prod, labels = labels).agentJudged(None, None, 20, AnsweredCards.Hidden)(FakeRequest())) shouldBe NOT_FOUND
    val dev  = controller(Mode.Dev, labels = labels, tmdbPosters = Some(howlsLookup))
    val html = contentAsString(dev.agentJudged(None, None, 20, AnsweredCards.Hidden)(FakeRequest()))
    html.indexOf("Ruchomy zamek Hauru") should (be > 0 and be < html.indexOf("Latcho Drom"))   // Poland's before Germany's
    html should include("<b>Howl&#x27;s Moving Castle</b>")   // the row files no title: TMDB's
    html should include("<b>Latcho Drom - Good Road</b>")
    html should (include("class=\"card") and include("TMDB</a>") and include("Confirm right"))   // the review cards' own markup
    html should include("agent judged right · 2026-10-22")
    html should include("flagged · 2026-10-23")
    html should include("looks wrong: a 19′ short")
    html should include("/debug/review/listing?country=de&amp;venue=Rastst%C3%A4tte&amp;title=Latcho")
    html should include("/debug/review/tmdb-poster/1247239?country=de")
    contentAsString(dev.agentJudged(Some("de"), None, 20, AnsweredCards.Hidden)(FakeRequest())) should not include "Ruchomy zamek Hauru"
    // answered: the agent's row becomes the user's, and leaves the digest
    val item = ReviewDigest.pending(LabelsTsv.read(labels), Nil).head
    status(dev.answer()(FakeRequest().withBody(Json.obj("card" -> item.payload, "verdict" -> "right")))) shouldBe OK
    LabelsTsv.read(labels).head.note should startWith("review page: right: tmdb:4935 (was: right: agent judged")
    contentAsString(dev.agentJudged(None, None, 20, AnsweredCards.Hidden)(FakeRequest())) should (not include "Ruchomy zamek Hauru" and include("Latcho Drom"))
  }

  it should "offer to confirm or reject only a right or wrong verdict, and ask an undecided one for its verdict" in {
    val labels = tempDirectory("digest-verdicts").resolve("identity-judgements.tsv")
    LabelsTsv.write(labels, Seq(
      LabelRow("pl", "Kino Opalenica", "Ruchomy zamek Hauru", "tmdb:4935", "right", "AGENT-JUDGED 2026-10-22 (test): Miyazaki's", judged = "2026-10-22"),
      LabelRow("pl", "Kino Opalenica", "Psy 3", "tmdb:77", "wrong", "AGENT-JUDGED 2026-10-22 (test): another Psy", judged = "2026-10-22"),
      LabelRow("pl", "Kino Opalenica", "Seans niespodzianka", "tmdb:88", "undecided", "AGENT-JUDGED 2026-10-22 (test): no facts either way", judged = "2026-10-22")))
    val html = contentAsString(controller(Mode.Dev, labels = labels).agentJudged(None, Some("agent"), 20, AnsweredCards.Hidden)(FakeRequest()))
    // each card's verdict buttons, as (label, data-verdict) pairs, by billing
    val Card    = """(?s)<article class="card.*?</article>""".r
    val Button  = """<button type="button" class="btn (?:yes|none)[^"]*" data-verdict="(right|wrong)">([^<]+)</button>""".r
    val titles  = Seq("Ruchomy zamek Hauru", "Psy 3", "Seans niespodzianka")
    val buttons = Card.findAllIn(html).toSeq.map { card =>
      titles.find(card.contains).get -> Button.findAllMatchIn(card).map(m => (m.group(2), m.group(1))).toSeq
    }.toMap
    buttons.keySet shouldBe titles.toSet
    buttons("Ruchomy zamek Hauru") shouldBe Seq("Confirm right" -> "right", "Reject" -> "wrong")
    buttons("Psy 3") shouldBe Seq("Confirm wrong" -> "wrong", "Reject" -> "right")
    buttons("Seans niespodzianka") shouldBe Seq("Right film" -> "right", "Wrong film" -> "wrong")
    html should not include "Confirm undecided"
  }

  it should "filter by kind, and show the other judgements of a billing, the judge-cards evidence and an answer naming another film" in {
    val labels = Files.createDirectories(tempDirectory("agent-judged").resolve("test/resources/fixtures")).resolve("identity-judgements.tsv")
    LabelsTsv.write(labels, Seq(
      LabelRow("pl", "Kino Opalenica", "Ruchomy zamek Hauru", "tmdb:4935", "right", "AGENT-JUDGED 2026-10-22 (test): Miyazaki's", filmTitle = "Howl's Moving Castle (2004)", judged = "2026-10-22"),
      LabelRow("pl", "Kino Inne", "Ruchomy zamek Hauru", "tmdb:77", "wrong", "hand label: another film", state = "known-wrong", scope = "rows", reason = "kept")))
    Files.writeString(ReviewDigest.candidatesPath(labels), ReviewDigest.CandidatesHeader +
      "\nde\tRaststätte\tLatcho Drom\ttmdb:1247239\tLatcho Drom - Good Road (2024)\t2026-10-23\tlooks wrong: a 19′ short\n")
    val cards = ReviewDigest.judgeCardsPath(labels)
    Files.createDirectories(cards.getParent)
    Files.writeString(cards, "# cards\n\n## pl · «Ruchomy zamek Hauru» → tmdb:4935 Howl's Moving Castle\nsuggested: right, decisive\n\n## pl · «Other» → tmdb:1 Other\nnot this\n")
    val dev = controller(Mode.Dev, labels = labels)
    val agent = contentAsString(dev.agentJudged(None, Some("agent"), 20, AnsweredCards.Hidden)(FakeRequest()))
    agent should (include("Ruchomy zamek Hauru") and not include "Latcho Drom")
    agent should (include("Confirm right") and include("data-verdict=\"wrong\"") and include("Other film"))
    agent should (include("Kino Inne") and include("tmdb:77") and include("suggested: right, decisive") and not include "not this")
    contentAsString(dev.agentJudged(None, Some("candidate"), 20, AnsweredCards.Hidden)(FakeRequest())) should (include("Latcho Drom") and not include "Ruchomy zamek Hauru")
    // another film: the chosen one right, the agent's row in place its own, the file lint-clean in its keys (one row per key)
    val item = ReviewDigest.pending(LabelsTsv.read(labels), Nil).head
    val reply = dev.answer()(FakeRequest().withBody(Json.obj("card" -> item.payload, "verdict" -> "film", "ref" -> "tmdb:999")))
    status(reply) shouldBe OK
    LabelsTsv.read(labels).map(r => (r.venue, r.film, r.verdict)) should contain (("Kino Opalenica", "tmdb:999", "right"))
    LabelsTsv.read(labels).map(r => (r.venue, r.rawTitle, r.film)).distinct should have size LabelsTsv.read(labels).size
  }

  // An answer the labels file has not taken yet (no file configured, or its export failed) still hides its card: the
  // kind counts are of the cards still awaiting an answer, as the list is.
  it should "count by kind only the takes no answer stands for" in {
    val labels = tempDirectory("agent-judged-counts").resolve("identity-judgements.tsv")
    LabelsTsv.write(labels, Seq(LabelRow("pl", "Kino Opalenica", "Ruchomy zamek Hauru", "tmdb:4935", "right",
      "agent judged 2026-10-22 (test): x", judged = "2026-10-22")))
    Files.writeString(ReviewDigest.candidatesPath(labels), ReviewDigest.CandidatesHeader +
      "\nde\tRaststätte\tLatcho Drom\ttmdb:1247239\tLatcho Drom - Good Road (2024)\t2026-10-23\tlooks wrong: a 19′ short\n")
    val c = new ReviewServer(Mode.Dev, new ReviewAnswers(new InMemoryReviewAnswerStore), labels, clock, labelsFile = LabelsFile.Unconfigured)
    def kinds = "Agent-judged \\d+|Candidates \\d+".r.findAllIn(contentAsString(c.agentJudged(None, None, 20, AnsweredCards.Hidden)(FakeRequest()))).toSeq
    kinds shouldBe Seq("Agent-judged 1", "Candidates 1")
    val item = ReviewDigest.pending(LabelsTsv.read(labels), Nil).head
    status(c.answer()(FakeRequest().withBody(Json.obj("card" -> item.payload, "verdict" -> "right")))) shouldBe OK
    kinds shouldBe Seq("Agent-judged 0", "Candidates 1")
  }

  it should "still list an agent's judgement of a listing another tab answered for another film: that answer settles only its own film" in {
    val labels  = tempDirectory("cross-tab").resolve("identity-judgements.tsv")
    LabelsTsv.write(labels, Seq(LabelRow("pl", "Kino Opalenica", "FRANZ KAFKA", "tmdb:77", "wrong", "AGENT-JUDGED 2026-10-22 (test): not Franz",
      judged = "2026-10-22")))
    val dev   = controller(Mode.Dev, labels = labels)
    val queue = cardsOf(ReviewFixtures.source(now), Seq(ReviewCluster.of(Country.Poland, heldDecision) -> None)).head.payload(ReviewPage.Queue)
    status(dev.answer()(FakeRequest().withBody(Json.obj("card" -> queue, "verdict" -> "right")))) shouldBe OK
    // the queue's answer wrote Franz right and left the agent's tmdb:77 row the agent's: still awaiting the user
    LabelsTsv.read(labels).map(r => (r.film, r.verdict)) shouldBe Seq(("tmdb:77", "wrong"), ("tmdb:1157322", "right"))
    val html = contentAsString(dev.agentJudged(Some("pl"), None, 20, AnsweredCards.Hidden)(FakeRequest()))
    html should include("FRANZ KAFKA")
    html should include("agent judged wrong · 2026-10-22")
  }

  it should "say how many takes lie beyond its limit, the least sure first, with links to show more and all" in {
    val labels = tempDirectory("agent-judged-limit").resolve("identity-judgements.tsv")
    LabelsTsv.write(labels, (1 to 5).map(i => LabelRow("pl", "Kino Opalenica", s"Film $i", s"tmdb:$i", "right",
      s"AGENT-JUDGED 2026-11-13 (test, confidence ${if i == 5 then "medium" else "high"}): x", judged = "2026-11-13")))
    val html = contentAsString(controller(Mode.Dev, labels = labels).agentJudged(Some("pl"), None, 2, AnsweredCards.Hidden)(FakeRequest()))
    html should include("2 shown of 5")
    html should include("3 more beyond the limit")
    html should include("limit=4")
    html should include("limit=5")
    html.indexOf("Film 5") should (be > -1 and be < html.indexOf("Film 1"))
    html should include("""<span class="doubt medium">confidence medium</span>""")
  }

  "a candidate's TMDB poster" should "redirect to the poster TMDB names for it, and be not found when TMDB names none or no key is set" in {
    val looked = controller(Mode.Dev, tmdbPosters = Some(howlsLookup)).tmdbPoster(4935, Some("pl"))(FakeRequest())
    status(looked) shouldBe SEE_OTHER
    redirectLocation(looked) shouldBe Some(TmdbPosterLookupSpec.HowlsPoster)
    status(controller(Mode.Dev, tmdbPosters = Some(howlsLookup)).tmdbPoster(1575247, Some("pl"))(FakeRequest())) shouldBe NOT_FOUND
    status(controller(Mode.Dev).tmdbPoster(4935, Some("pl"))(FakeRequest())) shouldBe NOT_FOUND
  }

  "the queue" should "render the unmatched clusters with the venue's facts, the candidates and the explanation" in {
    val html = contentAsString(controller(Mode.Dev).queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest()))
    html should include("FRANZ KAFKA")
    html should include("""href="https://www.bilety24.pl/kino/967-franz-kafka-165208"""")
    html should include("Biografia Kafki.")                                 // the venue's synopsis
    html should include(s"""<img class="poster" src="${play.twirl.api.HtmlFormat.escape(tools.PosterProxy.proxy(services.review.ReviewFixtures.HeldPoster))}" alt="venue poster" loading="lazy"""")
    html should include("The venue gives no synopsis.")                     // Macbeth's venue gives none
    html should include("bilety24=165208")                                  // the feed's catalogue id, apart
    html should include("Kafka&#x27;s life.")                               // the candidate's overview
    html should include("86.4%")
    html should include("best rejected candidate 1157322")
    html should not include "Klondike"                                      // matched: not in the queue
  }

  it should "send the policy that lets it load the published review pages' Google fonts" in {
    val result = controller(Mode.Dev).queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest())
    headers(result).get("Content-Security-Policy") shouldBe Some(controllers.CspFilter.WithGoogleFonts)
  }

  it should "badge an unmatched card with its best candidate's probability, the no-match confidence named in the fold-out" in {
    val html = contentAsString(controller(Mode.Dev).queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest()))
    html should include("""<span class="conf" title="best candidate">86.4%</span>""")
    html should not include "no match 14.0%"
    html should include("<li>BelowThreshold · no-match confidence 14.0%</li>")
    // a cluster with no candidate has no probability to badge
    html should not include "best 0.0%"
  }

  it should "describe a candidate the corpus lacks from the resolver's own TMDB record, the corpus's poster kept when it has one" in {
    def queueOver(films: Map[TmdbId, FilmCard], records: Map[TmdbId, FilmCard]) = contentAsString(new ReviewPages(
      Helpers.stubControllerComponents(), Mode.Dev, Map(Country.Poland -> new InMemoryReviewSource(Seq(heldDecision),
        filmsHeld = films, recordsHeld = records)), new ReviewAnswers(new InMemoryReviewAnswerStore),
      tempFile("labels", ".tsv"), clock).queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest()))
    val record = FilmCard(kafka.tmdb, Some(ImdbId("tt22963134")), Some("Franz (TMDB)"), Some("Franz"), Some(2025), Seq("Agnieszka Holland"), Some(127), None, None)

    val recordOnly = queueOver(Map.empty, Map(kafka.tmdb -> record))
    recordOnly should include("<b>Franz (TMDB)</b>")
    recordOnly should include("2025 · Agnieszka Holland · 127 min")
    // no poster stored for it: the card asks for one live, the "no TMDB poster" placeholder taking its place should none load
    recordOnly should include("""src="/debug/review/tmdb-poster/1157322?country=pl"""")
    queueOver(Map.empty, Map(kafka.tmdb -> record.copy(poster = Some("https://image.tmdb.org/t/p/w185/hashed.jpg")))) should
      include("""src="https://image.tmdb.org/t/p/w185/hashed.jpg"""")   // the poster the poster evidence hashed
    recordOnly should not include "not in this country&#x27;s corpus"

    val both = queueOver(Map(kafka.tmdb -> kafka), Map(kafka.tmdb -> record))
    both should include("<b>Franz (TMDB)</b>")
    both should include("""src="https://image.tmdb.org/t/p/w185/kafka.jpg"""")
    both should include("Kafka&#x27;s life.")
  }

  "a card" should "show the cast the venue, its feed's catalogue and each candidate film state, cut short past five names" in {
    val fed     = models.ListingKey.Published("Planken Lichtspiele Mannheim", "FRANZ KAFKA", None, Nil)
    val venue   = (1 to 7).map(i => s"Venue Actor $i") :+ "<b>Bold</b> & Co"
    val catalog = Seq("Catalogue Actor 1", "Catalogue Actor 2")
    val tmdb    = (1 to 6).map(i => s"TMDB Actor $i")
    val html = contentAsString(new ReviewPages(Helpers.stubControllerComponents(), Mode.Dev, Map(Country.Poland -> new InMemoryReviewSource(
      Seq(heldDecision.copy(members = Seq(Held, fed))(heldDecision.trace)),
      slotsHeld = Map(Held -> SlotFacts(VenueFacts(cast = venue), now), fed -> SlotFacts(VenueFacts(year = Some(2025), cast = catalog), now)),
      feedsHeld = ReviewFixtures.webediaFeedOf(fed),
      recordsHeld = Map(kafka.tmdb -> kafka.copy(cast = tmdb)))), new ReviewAnswers(new InMemoryReviewAnswerStore),
      tempFile("labels", ".tsv"), clock).queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest()))
    // the venue's: its first five, the other three behind "+3 more", every name escaped
    html should include("<summary>Venue Actor 1, Venue Actor 2, Venue Actor 3, Venue Actor 4, Venue Actor 5 <span class=\"more\">+3 more</span></summary>")
    html should include("Venue Actor 6, Venue Actor 7, &lt;b&gt;Bold&lt;/b&gt; &amp; Co")
    html should not include "<b>Bold</b>"
    // the catalogue's, in its own block: two names, nothing to cut
    html should include("<dt>Cast</dt><dd><span class=\"cast\">Catalogue Actor 1, Catalogue Actor 2</span></dd>")
    // the candidate film's, from the resolver's stored TMDB record
    html should include("TMDB Actor 1, TMDB Actor 2, TMDB Actor 3, TMDB Actor 4, TMDB Actor 5 <span class=\"more\">+1 more</span>")
  }

  "the matchable page" should "show the basis and the veto's reason, filterable by basis" in {
    val c = controller(Mode.Dev)
    val all = contentAsString(c.matchable(Some("pl"), 0.5, None, 60, AnsweredCards.Hidden)(FakeRequest()))
    all should include("BelowThreshold (1)")
    all should include("Vetoed (1)")
    all should include("denied: another house&#x27;s season production")
    val vetoed = contentAsString(c.matchable(Some("pl"), 0.5, Some("Vetoed"), 60, AnsweredCards.Hidden)(FakeRequest()))
    vetoed should include("Macbeth")
    vetoed should not include "FRANZ KAFKA"
  }

  "the recently matched page" should "list the clusters matched in the window, by the slot write time" in {
    val html = contentAsString(controller(Mode.Dev).recent(Some("pl"), 48, 60, AnsweredCards.Hidden)(FakeRequest()))
    html should include("Klondike")
    html should include("2026-10-06 09:00 UTC")
    contentAsString(controller(Mode.Dev).recent(Some("pl"), 0, 60, AnsweredCards.Hidden)(FakeRequest())) should not include "Klondike"
  }

  "an answer" should "take its cluster out of the queue, an undo bring it back, each written into identity-judgements.tsv as it is given" in {
    val answers = new ReviewAnswers(new InMemoryReviewAnswerStore)
    val labels  = tempFile("labels", ".tsv")
    val c       = controller(Mode.Dev, answers, labels)
    val card    = heldCard
    val reply = contentAsJson(c.answer()(FakeRequest().withBody(Json.obj("card" -> card, "verdict" -> "right"))))
    (reply \ "exported").as[String] should startWith("identity-judgements.tsv: 1 added")
    (reply \ "path").as[String] shouldBe labels.toString
    // in the file at once, in the review page's own words: no export step
    LabelsTsv.read(labels) shouldBe Seq(LabelRow("pl", "Kino Opalenica", "FRANZ KAFKA", "tmdb:1157322", "right", "review page: right: Franz (2025)"))
    contentAsString(c.queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest())) should not include "FRANZ KAFKA"
    contentAsString(c.queue(Some("pl"), 60, AnsweredCards.Shown)(FakeRequest())) should include("""class="btn yes right on" data-verdict="right">Right film""")
    (contentAsJson(c.exportLabels()(FakeRequest())) \ "alreadyUsed").as[Int] shouldBe 1   // written once: not again

    // the undo a minute later takes the undone answer's row back as it is given
    val later  = controller(Mode.Dev, answers, labels, Clock.fixed(now.plusSeconds(60), ZoneOffset.UTC))
    val undone = contentAsJson(later.answer()(FakeRequest().withBody(Json.obj("card" -> card, "verdict" -> "undo"))))
    (undone \ "exported").as[String] should include("1 row of withdrawn answers taken back")
    LabelsTsv.read(labels) shouldBe empty
    contentAsString(c.queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest())) should include("FRANZ KAFKA")
    status(c.answer()(FakeRequest().withBody(Json.obj("card" -> card, "verdict" -> "film")))) shouldBe BAD_REQUEST
  }

  it should "be kept when the labels file cannot be written, the response saying why" in {
    val answers = new ReviewAnswers(new InMemoryReviewAnswerStore)
    val labels  = tempDirectory("labels")                    // a directory: no file can be read or written there
    val card    = heldCard
    val result  = controller(Mode.Dev, answers, labels).answer()(FakeRequest().withBody(Json.obj("card" -> card, "verdict" -> "right")))
    status(result) shouldBe OK
    (contentAsJson(result) \ "exportError").as[String] should startWith(s"not written to $labels")
    answers.current().map(_.title) shouldBe Seq("FRANZ KAFKA")
  }

  "the queue" should "rank by the listings an answer settles, and say on each card how many and why the resolver is unsure" in {
    val crowded = services.identity.measures.ResolverDecision((1 to 6).map(i => models.ListingKey.Published(s"Kino $i", "Kandydaci śmierci", None, Nil)),
      None, 0.48, services.identity.measures.ResolverDecision.Basis.BelowThreshold, Seq("best rejected candidate 1703629 at 52.3% (title overlap)"))()
    val pooled  = services.identity.measures.ResolverDecision(Seq(models.ListingKey.Published("Kino Z", "Dolly", None, Nil)), Some(TmdbId(500)), 0.7,
      services.identity.measures.ResolverDecision.Basis.PooledMatch, Nil)()
    val c = new ReviewPages(Helpers.stubControllerComponents(), Mode.Dev,
      Map(Country.Poland -> new InMemoryReviewSource(Seq(heldDecision, crowded, matchedDecision, pooled))),
      new ReviewAnswers(new InMemoryReviewAnswerStore), tempFile("labels", ".tsv"), clock)
    val html = contentAsString(c.queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest()))
    val order = Seq("Kandydaci śmierci", "FRANZ KAFKA", "Dolly").map(t => html.indexOf(s"""<span class="raw-title">$t</span>"""))
    order should not contain -1
    order shouldBe order.sorted
    html should include("""<span class="settles">settles 6 listings</span> · <span class="unsure">52.3% unsure</span>""")
    html should include("""<span class="reason">best candidate held below the cut at 52%</span>""")
    html should include("""<span class="reason">PooledMatch take at 70%</span>""")
    html should not include "Klondike"                                       // an own take the stages agree on
  }

  it should "take a cluster the reviewer can't determine off the list, and label nothing for it" in {
    val answers = new ReviewAnswers(new InMemoryReviewAnswerStore)
    val labels  = tempFile("labels", ".tsv")
    val c       = controller(Mode.Dev, answers, labels)
    contentAsString(c.queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest())) should include("""data-verdict="unsure">Can't determine""")
    val card    = heldCard
    val reply = contentAsJson(c.answer()(FakeRequest().withBody(Json.obj("card" -> card, "verdict" -> "unsure"))))
    contentAsString(c.queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest())) should not include "FRANZ KAFKA"

    (reply \ "exported").as[String] should startWith("identity-judgements.tsv: 0 added")
    (reply \ "exported").as[String] should not include "not exported"   // no film to label is the answer, not a gap
    LabelsTsv.read(labels) shouldBe empty
  }

  "every review page" should "read its countries side by side, not one after another" in {
    // Each country's read waits until the other's has started: read in turn, the first would wait out the barrier.
    val barrier = new java.util.concurrent.CyclicBarrier(2)
    def meeting(held: Seq[services.identity.measures.ResolverDecision]) =
      decidingAfter(held)(() => { barrier.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS); () })
    val c = new ReviewPages(Helpers.stubControllerComponents(), Mode.Dev,
      Map(Country.Poland -> meeting(Seq(heldDecision)), Country.UnitedKingdom -> meeting(Nil)),
      new ReviewAnswers(new InMemoryReviewAnswerStore), tempFile("labels", ".tsv"), clock)
    val html = contentAsString(c.queue(None, 60, AnsweredCards.Hidden)(FakeRequest()))
    html should not include "could not read"
    html should include("FRANZ KAFKA")
  }

  it should "hand back its result before its reads answer, holding no request thread on them" in {
    val release = new java.util.concurrent.CountDownLatch(1)
    val held    = decidingAfter(Seq(heldDecision))(() => { release.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS); () })
    val c = new ReviewPages(Helpers.stubControllerComponents(), Mode.Dev, Map(Country.Poland -> held),
      new ReviewAnswers(new InMemoryReviewAnswerStore), tempFile("labels", ".tsv"), clock)
    val pages = Seq(c.queue(Some("pl"), 60, AnsweredCards.Hidden), c.matchable(Some("pl"), 0.5, None, 60, AnsweredCards.Hidden),
      c.recent(Some("pl"), 48, 60, AnsweredCards.Hidden)).map(_(FakeRequest()))
    pages.map(_.isCompleted) shouldBe Seq(false, false, false)
    release.countDown()
    contentAsString(pages.head) should include("FRANZ KAFKA")
  }

  /** A source over `held` whose decisions are read only once `gate` lets them through. */
  private def decidingAfter(held: Seq[services.identity.measures.ResolverDecision])(gate: () => Unit): ReviewSource = new ReviewSource {
    private val source = new InMemoryReviewSource(held)
    export source.{decisions as _, *}
    def decisions(scope: services.review.DecisionScope) = { gate(); source.decisions(scope) }
  }

  /** `parties` reads, each held until every other has started. */
  private final class SideBySide(parties: Int) {
    private val barrier = new java.util.concurrent.CyclicBarrier(parties)
    def meet[A](read: => A): A = { barrier.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS); read }
  }

  "the recently matched page" should "read the slot times while it reads the decisions" in {
    // Each read waits until the other has started: read in turn, the first would wait out the barrier.
    val reads = new SideBySide(2); import reads.meet
    val meeting: ReviewSource = new ReviewSource {
      private val source = ReviewFixtures.source(now)
      export source.{decisions as _, updatedSince as _, *}
      def decisions(scope: services.review.DecisionScope) = meet(source.decisions(scope))
      def updatedSince(since: Instant)      = meet(source.updatedSince(since))
    }
    val html = contentAsString(new ReviewPages(Helpers.stubControllerComponents(), Mode.Dev, Map(Country.Poland -> meeting),
      new ReviewAnswers(new InMemoryReviewAnswerStore), tempFile("labels", ".tsv"), clock).recent(Some("pl"), 48, 60, AnsweredCards.Hidden)(FakeRequest()))
    html should not include "could not read"
    html should include("Klondike")
  }

  "a card" should "read its listings, pages, feeds and films side by side, not one after another" in {
    // Each of the five reads waits until the others have started: read in turn, the first would wait out the barrier.
    val reads = new SideBySide(5); import reads.meet
    val meeting: ReviewSource = new ReviewSource {
      private val source = ReviewFixtures.source(now)
      export source.{slots as _, venuePages as _, feeds as _, films as _, filmRecords as _, *}
      def slots(listingKeys: Seq[String])          = meet(source.slots(listingKeys))
      def venuePages(urls: Seq[String])            = meet(source.venuePages(urls))
      def feeds(listings: Seq[(String, String)])   = meet(source.feeds(listings))
      def films(tmdbIds: Seq[TmdbId])                 = meet(source.films(tmdbIds))
      def filmRecords(tmdbIds: Seq[TmdbId])           = meet(source.filmRecords(tmdbIds))
    }
    val card = cardsOf(meeting, Seq(ReviewCluster.of(Country.Poland, heldDecision) -> None)).head
    card.members.map(_.venue) shouldBe Seq("Kino Opalenica")
  }

  "every review page" should "show the clusters of the source's latest decisions read, not those it kept from an earlier one" in {
    var held = Seq(heldDecision)
    val rereading: ReviewSource = new ReviewSource {
      private val source = ReviewFixtures.source(now)
      export source.{decisions as _, *}
      def decisions(scope: services.review.DecisionScope) = held                                   // the same read until it changes
    }
    val c = new ReviewPages(Helpers.stubControllerComponents(), Mode.Dev, Map(Country.Poland -> rereading),
      new ReviewAnswers(new InMemoryReviewAnswerStore), tempFile("labels", ".tsv"), clock)
    contentAsString(c.queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest())) should include("FRANZ KAFKA")
    held = Seq(vetoedDecision)
    val html = contentAsString(c.queue(Some("pl"), 60, AnsweredCards.Hidden)(FakeRequest()))
    html should include("Macbeth")
    html should not include "FRANZ KAFKA"
  }

  "every review page" should "show 20 cards unless asked for more, the routes' default the one its links leave out" in {
    val routes = FixtureFile.resource("routes").linesIterator.filter(_.contains("/debug/review")).toSeq
    val limits = routes.flatMap(line => """limit: Int \?= (\w+)""".r.findFirstMatchIn(line).map(_.group(1)))
    limits should have size 4                                       // the queue, the matchable, recent and Agent-judged pages
    limits.distinct shouldBe Seq(ReviewView.DefaultLimit.toString)
    ReviewView.DefaultLimit shouldBe 20
  }
}

