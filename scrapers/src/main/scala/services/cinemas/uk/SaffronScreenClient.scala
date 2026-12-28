package services.cinemas.uk

import java.time.{Instant, LocalDate}

import models.*
import tools.HttpFetch

/**
 * Saffron Screen, read off its own site (`data/uk/roster.json` primary `saffronScreen`, `https://saffronscreen.com`): the two
 * WordPress REST collections its booking page draws, the screenings (every one published, to 2027-05-30 at 2026-12-04) and
 * the films ([[SaffronScreenParser]]), a hundred to a page, so four requests in all and none per day or per film.
 *
 * flicks.co.uk, this venue's only source until now, is retired (it answers every route 403). A failure throws, the scrape
 * fails and the venue keeps its last listing.
 */
class SaffronScreenClient(
  source: HttpFetch,
  origin: String,
  venue:  Cinema,
  clock:  () => Instant
) extends OriginSiteClient(source, origin, venue, clock) {

  protected def films(today: LocalDate): Seq[CinemaMovie] =
    SaffronScreenParser.films(
      collection("screening", SaffronScreenClient.ScreeningFields)(SaffronScreenParser.screeningPage),
      collection("film", SaffronScreenClient.FilmFields)(SaffronScreenParser.filmPage), cinema, today)

  /** Every page of a collection: a full page is followed by the next, the first short one is the last (bounded). */
  @scala.annotation.tailrec
  private def collection[A](kind: String, fields: String, number: Int = 1, found: Seq[A] = Nil)(read: String => Seq[A]): Seq[A] = {
    val items = read(page(s"/wp-json/wp/v2/$kind?per_page=${SaffronScreenClient.PageSize}&page=$number&_fields=$fields"))
    if SaffronScreenClient.isLast(items.size, number) then found ++ items
    else collection(kind, fields, number + 1, found ++ items)(read)
  }
}

object SaffronScreenClient {
  val PageSize        = 100
  val MaxPages        = 20
  val ScreeningFields = "film_id,time,booking_url"
  val FilmFields      = "film_id,title,link,certificate,director,cast,image,description,details,trailer_id"

  /** Whether a page of `size` items, the `number`th, ends its collection: a short page, or the bound. */
  def isLast(size: Int, number: Int): Boolean = size < PageSize || number >= MaxPages
}
