package services.review

import models.TmdbId
import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

import java.time.Instant

/** The answer history's meaning (shared by every store), the import of the hand-built pages' answers
 *  (run against a copy of the user's 71), and the answer the review page posts. */
class ReviewAnswersSpec extends AnyFlatSpec with Matchers {

  private val at = Instant.parse("2026-10-06T08:00:00Z")
  private val m1 = ReviewMember("Kino A", "Film", Some("https://a/film"))
  private val m2 = ReviewMember("Kino B", "Film", None)
  private def answer(verdict: ReviewVerdict, members: Seq[ReviewMember] = Seq(m1), clusterId: Option[ReviewClusterId] = None) =
    ReviewAnswer(clusterId.getOrElse(ReviewClusterId.of(members)), "pl", ReviewPage.Queue, verdict, None,
      Some(FilmFacts(FilmRef.tmdb(TmdbId(1)))), "Film", members, "dev", at)

  "the current answer" should "be the latest for a cluster, and none once that is an undo" in {
    ReviewAnswers.current(Seq(answer(ReviewVerdict.Right), answer(ReviewVerdict.Wrong))).map(_.verdict) shouldBe Seq(ReviewVerdict.Wrong)
    ReviewAnswers.current(Seq(answer(ReviewVerdict.Right), answer(ReviewVerdict.Undo))) shouldBe empty
    ReviewAnswers.current(Seq(answer(ReviewVerdict.Right), answer(ReviewVerdict.Undo), answer(ReviewVerdict.Event)))
      .map(_.verdict) shouldBe Seq(ReviewVerdict.Event)
  }

  it should "cover a cluster that has since gained a listing" in {
    val index = new ReviewAnswers.Index(ReviewAnswers.current(Seq(answer(ReviewVerdict.Event))))
    index.answerFor(ReviewClusterId.of(Seq(m1, m2)), Seq(m1, m2)).map(_.verdict) shouldBe Some(ReviewVerdict.Event)
    index.answerFor(ReviewClusterId.of(Seq(m2)), Seq(m2)) shouldBe None
  }

  it should "be withdrawn by an undo given on the card that cluster has since become" in {
    val grown = Seq(m1, m2)
    val index = new ReviewAnswers.Index(ReviewAnswers.current(Seq(answer(ReviewVerdict.Wrong), answer(ReviewVerdict.Undo, grown))))
    index.answerFor(ReviewClusterId.of(grown), grown) shouldBe None
  }

  it should "withdraw only the answer its card showed, not another cluster's sharing a listing" in {
    val m3      = ReviewMember("Kino C", "Film", None)
    val before  = answer(ReviewVerdict.Right, Seq(m1, m2))            // m2 was in m1's cluster then
    val moved   = answer(ReviewVerdict.Wrong, Seq(m2, m3))            // and is in another's now
    val current = ReviewAnswers.current(Seq(before, moved, answer(ReviewVerdict.Undo, Seq(m2, m3))))
    new ReviewAnswers.Index(current).answerFor(ReviewClusterId.of(Seq(m1)), Seq(m1)).map(_.verdict) shouldBe Some(ReviewVerdict.Right)
  }

  it should "be replaced by a newer answer on the card that cluster has since become, which an undo then leaves none" in {
    val grown   = Seq(m1, m2)
    val history = Seq(answer(ReviewVerdict.Right), answer(ReviewVerdict.Wrong, grown))
    ReviewAnswers.current(history).map(_.verdict) shouldBe Seq(ReviewVerdict.Wrong)
    val undone  = new ReviewAnswers.Index(ReviewAnswers.current(history :+ answer(ReviewVerdict.Undo, grown)))
    undone.answerFor(ReviewClusterId.of(grown), grown) shouldBe None   // not the Right the grown card re-answered
  }

  it should "follow the time each answer was given, whatever order a store hands them back in" in {
    val earlier = answer(ReviewVerdict.Right).copy(at = at.minusSeconds(60))
    ReviewAnswers.current(Seq(answer(ReviewVerdict.Wrong), earlier)).map(_.verdict) shouldBe Seq(ReviewVerdict.Wrong)
  }

  "importing" should "add each answer once, however often it runs" in {
    val answers = new ReviewAnswers(new InMemoryReviewAnswerStore)
    val first   = answer(ReviewVerdict.Right).copy(legacyId = Some(LegacyAnswerId("a")))
    answers.importAll(Seq(first)) shouldBe 1
    answers.importAll(Seq(first)) shouldBe 0
    answers.history() should have size 1
  }

  "the hand-built review pages' answers" should "import whole, the film each card showed kept" in {
    val json   = FixtureFile.resource("/review/all-answers.json")
    val parsed = ReviewImport.parse(json)
    parsed should have size 71
    parsed.groupBy(a => (a.page, a.verdict)).view.mapValues(_.size).toMap shouldBe Map(
      (ReviewPage.Matchable, ReviewVerdict.Right) -> 36, (ReviewPage.Queue, ReviewVerdict.NoneOfThese) -> 8,
      (ReviewPage.Queue, ReviewVerdict.Film) -> 7, (ReviewPage.Matchable, ReviewVerdict.Event) -> 5,
      (ReviewPage.Queue, ReviewVerdict.Event) -> 4, (ReviewPage.Queue, ReviewVerdict.Bill) -> 4,
      (ReviewPage.Matchable, ReviewVerdict.Wrong) -> 4, (ReviewPage.Matchable, ReviewVerdict.Film) -> 2,
      (ReviewPage.Recent, ReviewVerdict.Bill) -> 1)
    parsed.forall(_.legacyId.isDefined) shouldBe true

    val streetcar = parsed.find(_.legacyId.contains(LegacyAnswerId("a3d2a998c98ae2c6"))).get
    streetcar.shown.map(_.ref.render) shouldBe Some("tmdb:291289")
    streetcar.members.map(_.venue) shouldBe Seq("Prince Charles London")
    val macbeth = parsed.find(_.legacyId.contains(LegacyAnswerId("458ee358a5f7de86"))).get
    macbeth.ref.map(_.render) shouldBe Some("tmdb:1703622")
    val lotr = parsed.find(_.legacyId.contains(LegacyAnswerId("67a6f0aebd11b498"))).get
    lotr.shown.map(_.ref.render) shouldBe Some("tmdb:122")                  // recently matched: the matched film
    val kafka = parsed.find(_.legacyId.contains(LegacyAnswerId("54db3d68e38702ef"))).get
    kafka.shown.map(_.ref.render) shouldBe Some("filmweb:10008278")         // matchable: the labelled film

    // every answer becomes rows (or says why not), and its export is idempotent
    val (rows, _) = LabelsExport.merge(Nil, parsed)
    LabelsExport.merge(rows, parsed)._1 shouldBe rows
  }

  "a posted answer" should "carry a warning when the chosen film contradicts the venue's own facts" in {
    val card = Json.obj("clusterId" -> "c1", "country" -> "pl", "page" -> "matchable", "title" -> "Queen",
      "listings" -> Json.arr(Json.obj("rawTitle" -> "Queen", "page" -> "https://p/q", "year" -> 2020, "directors" -> Json.arr(),
        "venues" -> Json.arr("Planken"))),
      "shown" -> Json.obj("ref" -> "tmdb:519465", "title" -> "Queen of Hearts", "year" -> 2019, "directors" -> Json.arr("May el-Toukhy")),
      "films" -> Json.arr(Json.obj("ref" -> "tmdb:1", "title" -> "Queen Rock Montreal", "year" -> 1981, "directors" -> Json.arr())))
    val right = AnswerRequest.parse(Json.obj("card" -> card, "verdict" -> "right"), "dev", at).toOption.get
    right.warnings shouldBe empty                                           // 2020 vs 2019: one year either side is no contradiction
    val other = AnswerRequest.parse(Json.obj("card" -> card, "verdict" -> "film", "ref" -> "https://www.themoviedb.org/movie/1-queen"), "dev", at)
      .toOption.get
    other.ref shouldBe Some(FilmRef.tmdb(TmdbId(1)))
    other.warnings shouldBe Seq("Planken states Queen is from 2020; Queen Rock Montreal (1981) is from 1981")
    AnswerRequest.parse(Json.obj("card" -> card, "verdict" -> "film", "ref" -> "not a link"), "dev", at).isLeft shouldBe true
    AnswerRequest.parse(Json.obj("card" -> card, "verdict" -> "maybe"), "dev", at).isLeft shouldBe true
  }

  "a posted answer with a malformed body" should "be refused as before, or read as far as it goes" in {
    val whole = Json.obj("clusterId" -> "c1", "country" -> "pl", "page" -> "matchable", "title" -> "Q")
    AnswerRequest.parse(Json.obj("verdict" -> "right"), "dev", at) shouldBe Left("no card")
    AnswerRequest.parse(Json.obj("card" -> play.api.libs.json.JsNull, "verdict" -> "right"), "dev", at) shouldBe Left("no clusterId")
    AnswerRequest.parse(Json.obj("card" -> (whole ++ Json.obj("country" -> 5)), "verdict" -> "right"), "dev", at) shouldBe Left("no country")
    AnswerRequest.parse(Json.obj("card" -> whole, "verdict" -> 3), "dev", at) shouldBe Left("unknown verdict")
    // a mistyped list of films, or one holding a non-object, is no films, never a refusal
    AnswerRequest.parse(Json.obj("card" -> (whole ++ Json.obj("films" -> Json.arr(7), "listings" -> "x")), "verdict" -> "right"), "dev", at)
      .toOption.get.members shouldBe Nil
  }

  "a card's payload" should "name a listing the venues share once, with its venues, and read back as every member" in {
    import models.ListingKey
    val page    = "https://www.flicks.us/movie/bts-world-tour/"
    val members = (1 to 300).map(i => ListingKey.Native(s"Cinema $i", page, "BTS WORLD TOUR")) :+
      ListingKey.Published("Kino Muza", "Macbeth", Some(1971), Seq("Roman Polański"))
    val decision = ReviewFixtures.heldDecision.copy(members = members)(services.identity.measures.DecisionTrace.Empty)
    val card     = ReviewCards.build(new InMemoryReviewSource(Seq(decision)), Seq(ReviewCluster.of(models.Country.UnitedStates, decision) -> (None: Option[Instant])),
      Nil, new ReviewAnswers.Index(Nil)).head
    val payload  = card.payload(ReviewPage.Recent)
    (payload \ "listings").as[Seq[play.api.libs.json.JsObject]].map(l => ((l \ "rawTitle").as[String], (l \ "venues").as[Seq[String]].size)) shouldBe
      Seq("BTS WORLD TOUR" -> 300, "Macbeth" -> 1)
    payload.toString.length should be < 15000                               // ~27 bytes a venue, not the listing's every fact again

    AnswerRequest.parse(Json.obj("card" -> payload, "verdict" -> "unsure"), "dev", at).toOption.get.members shouldBe
      members.map(ReviewMember.of)
  }
}
