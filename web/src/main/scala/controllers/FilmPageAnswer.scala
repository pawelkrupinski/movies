package controllers

import models.City
import play.api.mvc.{Result, Results}

import FilmDeepLinks.SlugHit

/** What a film page's lookup finds decides: render it, send it to its canonical address, or say it is not
 *  there. Left is the answer already; Right is the schedule to render. Pure: the lookup stays in
 *  [[FilmPageController]]. */
object FilmPageAnswer {

  /** A film asked for by slug: its own slug is canonical, a stale one is a permanent redirect that keeps the query,
   *  and an address whose film ended here while a namesake plays here a temporary one onto the namesake. */
  def bySlug(found: Option[SlugHit], slug: String, rawQuery: String)(implicit city: City): Either[Result, FilmSchedule] =
    found match {
      // A slug that reached the film but is not its address — a former billing-title
      // address, or a stale fold the fallback re-slugged — 301s onto the address, so a
      // shared link keeps working and crawlers consolidate on one URL per film.
      case Some(SlugHit.Addressed(schedule)) if schedule.slug.exists(_ != slug) =>
        Left(Results.MovedPermanently(withQuery(FilmHref.forSlug(schedule.slug, schedule.movie.title), rawQuery)))
      case Some(SlugHit.Addressed(schedule)) => Right(schedule)
      // Temporary: which film the address should open here follows what plays, and the
      // ended film is the address's own again once it does.
      case Some(SlugHit.LiveNamesake(schedule)) =>
        Left(Results.Found(withQuery(FilmHref.forSlug(schedule.slug, schedule.movie.title), rawQuery)))
      case None => Left(Results.NotFound(s"Film not found: $slug"))
    }

  private def withQuery(path: String, rawQuery: String): String = if (rawQuery.isEmpty) path else s"$path?$rawQuery"

  /** A film asked for by title: one with a slug lives at the slug's address. */
  def byTitle(found: Option[FilmSchedule], title: String)(implicit city: City): Either[Result, FilmSchedule] =
    found match {
      // A title with no usable slug has no other address to offer, so it renders rather than 301-ing to itself.
      case Some(schedule) if schedule.slug.isDefined =>
        Left(Results.MovedPermanently(FilmHref.forSlug(schedule.slug, schedule.movie.title)))
      case Some(schedule) => Right(schedule)
      case None           => Left(Results.NotFound(s"Film not found: $title"))
    }
}
