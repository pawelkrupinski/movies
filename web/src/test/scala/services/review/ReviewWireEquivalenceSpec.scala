package services.review

import clients.tools.FixtureFile
import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.identity.vocabulary.PosterAnswers

import java.time.Instant
import scala.util.{Failure, Success, Try}

/** The proof that decoding the review code's JSON into [[ReviewWire]] classes changed no value: frozen copies of the
 *  three hand-written readers (the lookups they replaced) against the new ones, over the recorded export, TMDB's recorded
 *  answer and a posted card, and every one-value mutation of each (a key removed, nulled or mistyped, at any depth). */
class ReviewWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val Mistypes = Seq(JsNull, JsNumber(5), JsString("x"), JsString(" 7 "), JsBoolean(true), Json.arr(1), Json.arr(), Json.obj())

  private def mutations(base: JsValue): Seq[JsValue] = base +: (base match {
    case obj: JsObject =>
      obj.fields.toSeq.flatMap { case (key, value) =>
        (obj - key) +: Mistypes.map(v => obj + (key -> v)) ++: mutations(value).tail.map(inner => obj + (key -> inner))
      }
    case arr: JsArray => arr.value.indices.flatMap(i => Mistypes.map(v => JsArray(arr.value.updated(i, v)))) ++
      arr.value.indices.flatMap(i => mutations(arr.value(i)).tail.map(inner => JsArray(arr.value.updated(i, inner))))
    case _ => Nil
  })

  private def outcome[A](run: => A): Either[String, A] = Try(run) match {
    case Success(value) => Right(value)
    case Failure(e)     => Left(e.getClass.getSimpleName)
  }

  // ---- frozen: ReviewImport -----------------------------------------------------------------------------------------
  private object FrozenImport {
    def parse(json: String): Seq[ReviewAnswer] = Json.parse(json).as[Seq[JsObject]].flatMap(answerOf)
    private def str(o: JsValue, name: String): Option[String] = (o \ name).asOpt[String].map(_.trim).filter(_.nonEmpty)
    private def int(o: JsValue, name: String): Option[Int] = (o \ name).asOpt[Int].orElse(str(o, name).flatMap(_.toIntOption))
    private def strings(o: JsValue, name: String): Seq[String] = (o \ name).asOpt[Seq[String]].getOrElse(Nil)
    private def filmOf(o: JsValue): Option[FilmFacts] = {
      val ref = str(o, "ref").flatMap(FilmRef.parse).orElse(int(o, "tmdb").map(id => FilmRef.tmdb(TmdbId(id)))).orElse(str(o, "imdb").flatMap(FilmRef.parse))
      ref.map(r => FilmFacts(r, str(o, "title").filterNot(_ == r.render), int(o, "year"), strings(o, "directors")))
    }
    private def answerOf(o: JsObject): Option[ReviewAnswer] = for {
      page    <- str(o, "page").flatMap(ReviewPage.byCode)
      verdict <- str(o, "verdict").flatMap(ReviewVerdict.byCode)
    } yield {
      val title   = str(o, "title").getOrElse("")
      val members = (o \ "members").asOpt[Seq[JsObject]].getOrElse(Nil).map { m =>
        val facts = (m \ "venueFacts").toOption.getOrElse(JsObject.empty)
        ReviewMember(str(m, "venue").getOrElse(""), title, str(m, "page"), int(facts, "year"), strings(facts, "directors"))
      }
      val candidates = (o \ "modelCandidates").asOpt[Seq[JsObject]].getOrElse(Nil).flatMap(filmOf)
      val shown = page match {
        case ReviewPage.Matchable => (o \ "labelledFilm").toOption.flatMap(filmOf)
        case ReviewPage.Recent    => (o \ "matchedFilm").toOption.flatMap(filmOf)
        case ReviewPage.Queue     => candidates.headOption
        case ReviewPage.Digest    => None
      }
      val ref   = str(o, "ref").flatMap(FilmRef.parse).orElse(int(o, "tmdb").map(id => FilmRef.tmdb(TmdbId(id))))
      val draft = ReviewAnswer(ReviewClusterId.of(members), str(o, "country").getOrElse(""), page, verdict, ref, shown, title, members,
        who = "import", at = str(o, "at").map(Instant.parse).getOrElse(Instant.EPOCH), legacyId = str(o, "itemId").map(LegacyAnswerId(_)))
      val chosenFacts = draft.chosen.flatMap(chosen => (shown.toSeq ++ candidates).find(_.ref == chosen))
      draft.copy(warnings = chosenFacts.toSeq.flatMap(FactCheck.warnings(members, _)))
    }
  }

  // ---- frozen: AnswerRequest ----------------------------------------------------------------------------------------
  private object FrozenRequest {
    def parse(body: JsValue, who: String, at: Instant): Either[String, ReviewAnswer] = {
      def str(o: JsValue, name: String) = (o \ name).asOpt[String].map(_.trim).filter(_.nonEmpty)
      def filmOf(o: JsValue): Option[FilmFacts] = str(o, "ref").flatMap(FilmRef.parse).map(ref =>
        FilmFacts(ref, str(o, "title"), (o \ "year").asOpt[Int], (o \ "directors").asOpt[Seq[String]].getOrElse(Nil)))
      for {
        card      <- (body \ "card").toOption.toRight("no card")
        clusterId <- str(card, "clusterId").toRight("no clusterId")
        country   <- str(card, "country").toRight("no country")
        page      <- str(card, "page").flatMap(ReviewPage.byCode).toRight("unknown page")
        verdict   <- str(body, "verdict").flatMap(ReviewVerdict.byCode).toRight("unknown verdict")
        ref       <- (verdict, str(body, "ref")) match {
                       case (ReviewVerdict.Film, None)       => Left("Other film needs a link or ref")
                       case (ReviewVerdict.Film, Some(text)) => FilmRef.parse(text).map(Some(_)).toRight(s"not a film link: $text")
                       case _                                => Right(None)
                     }
      } yield {
        val members = (card \ "listings").asOpt[Seq[JsObject]].getOrElse(Nil).flatMap(l =>
          (l \ "venues").asOpt[Seq[String]].getOrElse(Nil).map(venue => ReviewMember(venue, str(l, "rawTitle").getOrElse(""),
            str(l, "page"), (l \ "year").asOpt[Int], (l \ "directors").asOpt[Seq[String]].getOrElse(Nil))))
        val shown  = (card \ "shown").toOption.flatMap(filmOf)
        val films  = (card \ "films").asOpt[Seq[JsObject]].getOrElse(Nil).flatMap(filmOf)
        val answer = ReviewAnswer(ReviewClusterId(clusterId), country, page, verdict, ref, shown, str(card, "title").getOrElse(""), members, who, at)
        val chosen = answer.chosen.map(c => (shown.toSeq ++ films).find(_.ref == c).getOrElse(FilmFacts(c)))
        answer.copy(warnings = chosen.toSeq.flatMap(FactCheck.warnings(members, _)))
      }
    }
  }

  // ---- frozen: TmdbPosterLookup.answer ----------------------------------------------------------------------------------
  private def frozenTmdb(text: String): TmdbPosterLookup.Film = {
    val movie = Json.parse(text)
    TmdbPosterLookup.Film((movie \ "title").asOpt[String].filter(_.nonEmpty),
      (movie \ "release_date").asOpt[String].flatMap(_.take(4).toIntOption),
      (movie \ "poster_path").asOpt[String].map(PosterAnswers.FilmPosterBase + _))
  }

  "The review export" should "import as the frozen lookups did, over every item and one-value mutation of it" in {
    val items = Json.parse(FixtureFile.resource("/review/all-answers.json")).as[Seq[JsObject]]
    ReviewImport.parse(Json.stringify(JsArray(items))) shouldBe FrozenImport.parse(Json.stringify(JsArray(items)))
    var compared = 0
    items.foreach { item =>
      // each item alone, every mutation of it; long free text is dropped from the mutation base (it carries no reader field)
      val base = JsObject(item.fields.filterNot(f => f._1 == "venueSynopsis"))
      mutations(base).foreach { mutated =>
        val text = Json.stringify(JsArray(Seq(mutated)))
        withClue(text)(outcome(ReviewImport.parse(text)) shouldBe outcome(FrozenImport.parse(text)))
        compared += 1
      }
    }
    Seq("""[1]""", """{}""", """null""", """[[]]""", """[{}]""").foreach(text => outcome(ReviewImport.parse(text)) shouldBe outcome(FrozenImport.parse(text)))
    info(s"${items.size} items, $compared mutated bodies")
  }

  "A posted answer" should "parse as the frozen lookups did over every mutation" in {
    val at = Instant.parse("2026-12-14T10:00:00Z")
    val card = Json.obj("clusterId" -> "c1", "country" -> "pl", "page" -> "matchable", "title" -> "Queen",
      "listings" -> Json.arr(Json.obj("rawTitle" -> "Queen", "page" -> "https://p/q", "year" -> 2020, "directors" -> Json.arr("A"),
        "venues" -> Json.arr("Planken", "Muza"))),
      "shown" -> Json.obj("ref" -> "tmdb:519465", "title" -> "Queen of Hearts", "year" -> 2019, "directors" -> Json.arr("May el-Toukhy")),
      "films" -> Json.arr(Json.obj("ref" -> "tmdb:1", "title" -> "Queen Rock Montreal", "year" -> 1981, "directors" -> Json.arr())))
    var compared = 0
    for (verdict <- Seq(Json.obj("verdict" -> "right"), Json.obj("verdict" -> "film", "ref" -> "https://www.themoviedb.org/movie/1-queen"),
           Json.obj("verdict" -> "film"), Json.obj("verdict" -> "film", "ref" -> "not a link"))) {
      mutations(Json.obj("card" -> card) ++ verdict).foreach { body =>
        withClue(Json.stringify(body))(ReviewWire_parse(body, at) shouldBe FrozenRequest.parse(body, "dev", at))
        compared += 1
      }
    }
    Seq(JsNull, Json.arr(), JsString("s"), Json.obj()).foreach(body => ReviewWire_parse(body, at) shouldBe FrozenRequest.parse(body, "dev", at))
    info(s"$compared bodies")
  }

  private def ReviewWire_parse(body: JsValue, at: Instant) = AnswerRequest.parse(body, "dev", at)

  "TMDB's movie answer" should "read as the frozen lookups did over every mutation of the recorded answer" in {
    val recorded = Json.parse(FixtureFile.resource("/review/tmdb-movie-4935.json"))
    val bodies = mutations(recorded).map(Json.stringify) ++ Seq("null", "[]", "\"s\"", "5")
    bodies.foreach(text => withClue(text.take(200))(outcome(TmdbPosterLookup.answer(Success(text))) shouldBe outcome(Some(frozenTmdb(text)))))
    info(s"${bodies.size} bodies")
  }
}
