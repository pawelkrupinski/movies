package services.review

import models.TmdbId
import java.time.Instant

import play.api.libs.json.Json
import services.review.ReviewWire.{ImportFilm, ImportItem}

/**
 * The answers given on the hand-built review pages (the published artifacts), as [[ReviewAnswer]]s.
 * Each item carries the page it was given on (`review` — the queue —, `matchable`, `recent`), the
 * verdict and pasted ref, the cluster's members, and the film the card showed: the labelled film on
 * `matchable`, the resolver's match on `recent`, the best candidate on the queue.
 */
object ReviewImport {

  def parse(json: String): Seq[ReviewAnswer] = Json.parse(json).as[Seq[ImportItem]].flatMap(answerOf)

  /** A film object of the export (`labelledFilm`, `matchedFilm`, a `modelCandidates` entry). */
  private def filmOf(film: ImportFilm): Option[FilmFacts] = {
    val ref = film.ref.flatMap(FilmRef.parse).orElse(film.tmdb.map(id => FilmRef.tmdb(TmdbId(id)))).orElse(film.imdb.flatMap(FilmRef.parse))
    ref.map(r => FilmFacts(r, film.title.filterNot(_ == r.render), film.year, film.directors))
  }

  private def answerOf(item: ImportItem): Option[ReviewAnswer] = for {
    page    <- item.page.flatMap(ReviewPage.byCode)
    verdict <- item.verdict.flatMap(ReviewVerdict.byCode)
  } yield {
    val title   = item.title.getOrElse("")
    val members = item.members.map(m => ReviewMember(m.venue.getOrElse(""), title, m.page, m.year, m.directors))
    val candidates = item.candidates.flatMap(filmOf)
    val shown = page match {
      case ReviewPage.Matchable => item.labelledFilm.flatMap(filmOf)
      case ReviewPage.Recent    => item.matchedFilm.flatMap(filmOf)
      case ReviewPage.Queue     => candidates.headOption
      case ReviewPage.Digest    => None
    }
    val ref   = item.ref.flatMap(FilmRef.parse).orElse(item.tmdb.map(id => FilmRef.tmdb(TmdbId(id))))
    val draft = ReviewAnswer(ReviewClusterId.of(members), item.country.getOrElse(""), page, verdict, ref, shown, title, members,
      who = "import", at = item.at.map(Instant.parse).getOrElse(Instant.EPOCH), legacyId = item.legacyItem.map(LegacyAnswerId(_)))
    val chosenFacts = draft.chosen.flatMap(chosen => (shown.toSeq ++ candidates).find(_.ref == chosen))
    draft.copy(warnings = chosenFacts.toSeq.flatMap(FactCheck.warnings(members, _)))
  }
}
