package controllers

import java.net.URLDecoder
import java.nio.charset.StandardCharsets

import models.{CardId, City, ResolvedMovie}
import services.readmodel.WebReadModel

/** A film page's address resolved to its film's schedule in a city ([[FilmPageController]]): by title (`?title=`,
 *  re-decoded when a chat app encoded it twice) or by the canonical `/{city}/movie/{slug}`, the schedules
 *  [[MovieControllerService]]'s; a film the read model knows with nothing live here rendered with no showings
 *  rather than a 404 -- and the same film's page in each other city showing it ([[otherCities]]). */
final class FilmDeepLinks(readModel: WebReadModel, schedules: MovieControllerService) {
  import FilmDeepLinks.SlugHit
  private val logger = play.api.Logger(classOf[FilmDeepLinks])

  def film(city: City, title: String): Option[FilmSchedule] = {
    // Matched through the read model's title index rather than by folding every
    // schedule's title per request; among the films the index names, the first
    // in schedule order (earliest showtime) wins, as it always has — and only
    // those films are joined.
    def lookup(t: String): Option[FilmSchedule] = {
      val ids = readModel.filmTitles.idsFor(t).toSet
      if ids.isEmpty then None else schedules.schedulesFor(city, ids).headOption
    }
    // Telegram (and some other chat apps) re-percent-encode a pasted URL whose
    // query already carries %XX escapes: our `%20` becomes `%2520`, `%C5%BC`
    // becomes `%25C5%25BC`. Play decodes that once, so `title` arrives with a
    // literal `%20` / `%C5%BC` still in it and the direct match misses. On a
    // miss, decode the residual escapes once more and retry.
    val decoded: Option[String] =
      Option(title)
        .filter(FilmDeepLinks.looksPercentEncoded)
        .map(t => URLDecoder.decode(t, StandardCharsets.UTF_8))
    lookup(title).orElse(decoded.flatMap(lookup))
      .orElse(knownMovieFallback(city, title, decoded))
  }

  /** Resolve the canonical `/{city}/movie/{slug}` address.
   *
   *  `FilmSlugs` assigned the address, so it is also what reverses it — one
   *  film per slug, whether or not another film shares its title. The re-slug
   *  scan behind it is the fallback for a slug the map doesn't know: a link
   *  minted before a re-key, or the sub-second window while the read model
   *  reloads. Re-slugging alone is what USED to resolve every address, and on a
   *  same-title pair it could only ever reach one of the two films — it stays
   *  as a safety net, not as the rule.
   *
   *  An address whose film has nothing live here while a NAMESAKE (another film
   *  whose title folds to the same slug) plays here answers that namesake
   *  ([[SlugHit.LiveNamesake]], which the controller sends to its own address).
   *  The bare slug of a same-title pair belongs to the newest film corpus-wide, so
   *  it moves when a newer namesake arrives, and the films it names need not play
   *  in the same cities: a link a search index, a chat or a bookmark kept from
   *  when the address was the live film's would otherwise open the other one,
   *  empty. Resolving by what plays HERE makes that impossible whoever minted the
   *  link; the ended film is still served when nothing of its name plays here.
   *
   *  The fallback tie-breaks on the title rather than taking the head, because
   *  `toSchedules` orders by earliest showtime and that shifts through the day. */
  def filmBySlug(city: City, slug: String): Option[SlugHit] = {
    // A slug that is no film's address now but was one under the billing-title fold
    // joins its film too; the controller 301s it onto the current address.
    val slugs     = readModel.filmSlugs
    val addressed = slugs.idFor(slug).orElse(slugs.formerIdFor(slug))
    def reslugged(title: String): Boolean = tools.Slugify(title) == slug
    def namesakeHere(id: CardId): Option[FilmSchedule] =
      schedules.toSchedules(city).filter(s => s.resolved._id != id && reslugged(s.movie.title)).minByOption(_.movie.title)

    // An address the index knows joins ONE film; only an unknown one walks the
    // city's schedules — and then the corpus — re-slugging titles, the safety
    // net for a stale link.
    addressed.fold(schedules.toSchedules(city).filter(s => reslugged(s.movie.title)).minByOption(_.movie.title))(id => schedules.schedulesFor(city, Set(id)).headOption)
      .map(SlugHit.Addressed(_))
      .orElse(addressed.flatMap(id => namesakeHere(id).map { live =>
        logger.info(FilmDeepLinks.namesakeNote(city, slug, id, live.resolved._id))
        SlugHit.LiveNamesake(live)
      }))
      .orElse(readModelFallback(
        city,
        addressed.fold(readModel.allMovies().filter(m => reslugged(m.title)).minByOption(_.title))(readModel.movie),
        reference = s"slug='$slug'"
      ).map(SlugHit.Addressed(_)))
  }

  /** The same film's page in every other city of `city`'s country currently showing it
   *  ([[MovieControllerService.citiesShowing]]), each with its address. */
  def otherCities(schedule: FilmSchedule, city: City): Seq[(City, String)] =
    schedules.citiesShowing(schedule, city).map(sibling => sibling -> FilmHref.forSlug(schedule.slug, schedule.movie.title, sibling))

  /** Resilience for film deep-links: a title the read model KNOWS but that has no
   *  live schedule in this city right now must not 404 a shared/bookmarked link.
   *  Render the movie with an empty showings list instead. Almost every hit is an
   *  ended run: a crawler (OAI-SearchBot, ExaSearchBot, bingbot, Applebot) or an old
   *  link re-fetching a `/{city}/movie/{slug}` the sitemap or the other-cities modal
   *  listed while the film still played there — the census of 2026-11-12 found
   *  ~2,000 a day, 95% of them for films live in other cities and pruned here,
   *  the rest ended everywhere. That is traffic, logged at INFO. It also covers the
   *  sub-second window while the worker re-projects a film (`web_movies` and
   *  `web_screenings` arrive over two change streams), which reads the same and
   *  self-heals on the next load. A title the read model has never seen still
   *  returns None. */
  private def knownMovieFallback(city: City, title: String, decoded: Option[String]): Option[FilmSchedule] = {
    // Newest first, per `FilmTitles`: a same-title pair with no live schedule
    // here resolves to the film that holds the bare slug.
    def byTitle(t: String): Option[ResolvedMovie] =
      readModel.filmTitles.idsFor(t).iterator.flatMap(readModel.movie).nextOption()
    readModelFallback(city, byTitle(title).orElse(decoded.flatMap(byTitle)), reference = s"title='$title'")
  }

  /** Shared tail of both deep-link resolvers (by title and by slug): render the
   *  read model's copy of the movie with no showings. `reference` names whichever
   *  key the caller looked up, so the log line stays actionable. An ended run is
   *  traffic (crawlers, old links), logged at INFO. */
  private def readModelFallback(city: City, resolved: Option[ResolvedMovie], reference: String): Option[FilmSchedule] =
    resolved.map { movie =>
      logger.info(FilmDeepLinks.endedRunNote(city, reference, movie._id))
      schedules.filmSchedule(movie, cinemaFilmUrls = Seq.empty, showings = Seq.empty, city, schedules.nowIn(city).toLocalDate)
    }
}

object FilmDeepLinks {
  /** What a film-page address resolved to: the film it names, or — when that film has nothing live in the city —
   *  a live namesake answering the same slug, which the controller redirects to its own address. */
  enum SlugHit {
    case Addressed(schedule: FilmSchedule)
    case LiveNamesake(schedule: FilmSchedule)

    /** The schedule either way: the page that renders, or the one the redirect lands on. */
    def schedule: FilmSchedule
  }

  /** An address whose film ended here sent on to the live namesake: an old link (a search index, a share, a
   *  bookmark) kept from before the slug moved, or a film shown under two ids — handled, so INFO. */
  def namesakeNote(city: City, slug: String, filmId: CardId, namesakeId: CardId): String =
    s"film deep-link to a film with no live ${city.slug} schedule sent to its namesake playing there: " +
      s"slug='$slug' filmId=$filmId namesake=$namesakeId"

  /** A film with no live schedule here served without showtimes: an ended run. */
  def endedRunNote(city: City, reference: String, filmId: CardId): String =
    s"film deep-link to a film with no live ${city.slug} schedule (ended run), served without showtimes: $reference filmId=$filmId"

  private val PercentEscape = "%[0-9A-Fa-f]{2}".r

  /** Does the string still contain an unresolved `%XX` escape? Used to spot a
   *  doubly-encoded title (see [[FilmDeepLinks.film]]) without
   *  touching the normal, already-decoded path. */
  private def looksPercentEncoded(s: String): Boolean =
    PercentEscape.findFirstIn(s).isDefined
}
