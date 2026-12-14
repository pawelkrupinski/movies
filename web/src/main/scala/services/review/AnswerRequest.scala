package services.review

import java.time.Instant

import play.api.libs.json.JsValue
import services.review.ReviewWire.{AnswerBody, AnswerFilm}

/**
 * An answer as the review page posts it: the card's payload ([[ReviewCard.payload]]), the verdict, and —
 * for "Other film" / "This film" — the pasted link or chosen candidate. The chosen film's facts are
 * checked against the venues' own (year, directors) here, so the warning is kept with the answer.
 */
object AnswerRequest {
  def parse(body: JsValue, who: String, at: Instant): Either[String, ReviewAnswer] = {
    def filmOf(film: AnswerFilm): Option[FilmFacts] =
      film.ref.flatMap(FilmRef.parse).map(ref => FilmFacts(ref, film.title, film.year, film.directors))
    val posted = body.as[AnswerBody]
    for {
      card      <- posted.card.toRight("no card")
      clusterId <- card.cluster.toRight("no clusterId")
      country   <- card.country.toRight("no country")
      page      <- card.page.flatMap(ReviewPage.byCode).toRight("unknown page")
      verdict   <- posted.verdict.flatMap(ReviewVerdict.byCode).toRight("unknown verdict")
      ref       <- (verdict, posted.ref) match {
                     case (ReviewVerdict.Film, None)       => Left("Other film needs a link or ref")
                     case (ReviewVerdict.Film, Some(text)) => FilmRef.parse(text).map(Some(_)).toRight(s"not a film link: $text")
                     case _                                => Right(None)
                   }
    } yield {
      // each listing the payload names once, at every venue that lists it
      val members = card.listings.flatMap(l =>
        l.venues.map(venue => ReviewMember(venue, l.rawTitle.getOrElse(""), l.page, l.year, l.directors)))
      val shown  = card.shown.flatMap(filmOf)
      val films  = card.films.flatMap(filmOf)
      val answer = ReviewAnswer(ReviewClusterId(clusterId), country, page, verdict, ref, shown, card.title.getOrElse(""), members, who, at)
      val chosen = answer.chosen.map(c => (shown.toSeq ++ films).find(_.ref == c).getOrElse(FilmFacts(c)))
      answer.copy(warnings = chosen.toSeq.flatMap(FactCheck.warnings(members, _)))
    }
  }
}
