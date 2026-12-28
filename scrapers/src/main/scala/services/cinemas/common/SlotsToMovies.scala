package services.cinemas.common

import java.time.LocalDateTime

import scala.collection.immutable
import scala.util.chaining.*

import models.*

/** What makes two of a film's showtimes one showing, of which the fold keeps the first: they agree on a key, or no
  * two are one. */
private[cinemas] sealed trait SameShowing {
  def distinct(showtimes: Seq[Showtime]): Seq[Showtime]
}

private[cinemas] object SameShowing {
  /** Two showtimes are one when `key` gives them equal keys. */
  final case class On[K](key: Showtime => K) extends SameShowing {
    def distinct(showtimes: Seq[Showtime]): Seq[Showtime] = showtimes.distinctBy(key)
  }

  /** No two are one: every showtime is kept, a repeated one too. */
  case object KeepEvery extends SameShowing {
    def distinct(showtimes: Seq[Showtime]): Seq[Showtime] = showtimes
  }
}

/** One screening as a plain listing scraper reads it: a cleaned film title, its time, and
  * the few links/tokens the page carries. A client whose films carry nothing more builds these
  * and hands them to [[SlotsToMovies.basic]] instead of declaring its own slot type and
  * [[CinemaMovie]] assembly. A client whose page says more about the film (year, runtime,
  * cast, a detail record) keeps its own slot type and [[SlotsToMovies.fold]]. */
private[cinemas] final case class ScrapedSlot(
  title:      String,
  dateTime:   LocalDateTime,
  bookingUrl: Option[String] = None,
  filmUrl:    Option[String] = None,
  posterUrl:  Option[String] = None,
  room:       Option[String] = None,
  format:     List[String]   = Nil,
  facts:      ListingFacts   = ListingFacts()
)

/** A screening its venue sells by its own booking link, billed in its formats: a client's slot type, folded by its
  * film's title with [[SlotsToMovies.fold]] and this as its [[Showtime]]. */
private[cinemas] trait BookedScreening {
  def dateTime: LocalDateTime
  def booking:  Option[String]
  def format:   List[String]
  def showtime: Showtime = Showtime(dateTime, booking, None, format)
}

/** One screening card of a page that lists a card per screening, each card linking its film's own page by slug and
  * none selling a ticket (the venue books by phone or a form): folded by [[SlotsToMovies.byFilmPage]]. */
private[cinemas] final case class FilmPageCard(
  title:     String,
  filmSlug:  String,
  dateTime:  LocalDateTime,
  posterUrl: Option[String] = None,
  year:      Option[Int]    = None,
  genres:    Seq[String]    = Seq.empty
)

/** One screening of a listing that keys its films by their page's slug and prints each film's genres beside it, with
  * its booking link, its poster and, where the venue says, its room: folded by [[SlotsToMovies.bySlug]]. */
private[cinemas] final case class SluggedScreening(
  slug:       String,
  title:      String,
  genres:     Seq[String],
  dateTime:   LocalDateTime,
  bookingUrl: Option[String],
  posterUrl:  Option[String],
  room:       Option[String] = None
)

/** The film facts a listing row prints beside its screening (a `reż.` credit line, a genre label, an age badge):
  * each optional, all of them EXISTING [[Movie]] / [[CinemaMovie]] fields (a scrape-side carrier, no model field of
  * its own). [[ListingFacts.firstStated]] folds one film's rows into the first value each field states. */
private[cinemas] final case class ListingFacts(
  directors:     Seq[String]    = Seq.empty,
  countries:     Seq[String]    = Seq.empty,
  year:          Option[Int]    = None,
  runtime:       Option[Int]    = None,
  genres:        Seq[String]    = Seq.empty,
  ageRating:     Option[String] = None,
  synopsis:      Option[String] = None,
  trailerUrl:    Option[String] = None,
  originalTitle: Option[String] = None,
  cast:          Seq[String]    = Seq.empty
)

private[cinemas] object ListingFacts {
  /** One film's facts from its rows': per field, the first row that states it. */
  def firstStated(rows: Seq[ListingFacts]): ListingFacts = ListingFacts(
    directors     = rows.map(_.directors).find(_.nonEmpty).getOrElse(Seq.empty),
    countries     = rows.map(_.countries).find(_.nonEmpty).getOrElse(Seq.empty),
    year          = rows.flatMap(_.year).headOption,
    runtime       = rows.flatMap(_.runtime).headOption,
    genres        = rows.map(_.genres).find(_.nonEmpty).getOrElse(Seq.empty),
    ageRating     = rows.flatMap(_.ageRating).headOption,
    synopsis      = rows.flatMap(_.synopsis).headOption,
    trailerUrl    = rows.flatMap(_.trailerUrl).headOption,
    originalTitle = rows.flatMap(_.originalTitle).headOption,
    cast          = rows.map(_.cast).find(_.nonEmpty).getOrElse(Seq.empty)
  )

  extension (facts: ListingFacts) {
    /** The film `title` with the facts' [[Movie]] fields. */
    def movie(title: String): Movie = Movie(title, runtimeMinutes = facts.runtime, releaseYear = facts.year,
      countries = facts.countries, genres = facts.genres, originalTitle = facts.originalTitle)

    /** `film` with the facts' [[CinemaMovie]] fields; its own stay where the facts state none. */
    def onto(film: CinemaMovie): CinemaMovie = film.copy(
      director   = if facts.directors.nonEmpty then facts.directors else film.director,
      cast       = if facts.cast.nonEmpty then facts.cast else film.cast,
      synopsis   = facts.synopsis.orElse(film.synopsis),
      trailerUrl = facts.trailerUrl.orElse(film.trailerUrl),
      ageRating  = facts.ageRating.orElse(film.ageRating)
    )
  }
}

/** One screening row of a listing that links its film's page, may sell a ticket, and prints the film's
  * [[ListingFacts]]: folded by [[SlotsToMovies.byTitleAndFilmPage]]. */
private[cinemas] final case class CreditedScreening(
  title:      String,
  filmUrl:    Option[String],
  dateTime:   LocalDateTime,
  bookingUrl: Option[String],
  facts:      ListingFacts
)

/** The "fold raw screening slots into [[CinemaMovie]]s" shape every cinema
  * scraper repeats: group the per-screening slots by one film's key (its cleaned
  * title, or a feed's film id / slug), turn each group's slots into
  * deduplicated, time-ordered [[Showtime]]s, drop a film whose slots all
  * collapsed to nothing, build one [[CinemaMovie]] per surviving key, and order
  * the result (title-sorted unless the scraper asks otherwise).
  *
  * Only the grouping key, the slot → [[Showtime]] mapping, the dedup key, the
  * per-film [[CinemaMovie]] assembly and the output order differ between
  * scrapers; this captures the invariant skeleton (group → map → distinct →
  * sort → empty-drop → order) so a fix to the merge/dedup/ordering rule lands
  * in every scraper at once.
  *
  * @tparam S the scraper's own raw-slot type (one per screening).
  * @tparam K the grouping key: one film per distinct key. */
private[cinemas] object SlotsToMovies {

  /** One film's slots as a fold hands them to its builder: the slots `groupBy` put under one key, so there is always a
    * [[first]] (encounter order kept); every other use is the plain sequence. */
  final class SlotGroup[+S](val first: S, val rest: List[S]) extends immutable.AbstractSeq[S] {
    override def length: Int = rest.length + 1
    override def apply(index: Int): S = if index == 0 then first else rest(index - 1)
    override def iterator: Iterator[S] = Iterator.single(first) ++ rest.iterator
    /** The slot with the least key, the earliest met on a tie: a group is never empty, so there is always one. */
    def leastBy[B](key: S => B)(using ordering: Ordering[B]): S =
      rest.foldLeft(first)((best, slot) => if ordering.lt(key(slot), key(best)) then slot else best)
    /** The slot with the greatest key, the earliest met on a tie. */
    def greatestBy[B](key: S => B)(using ordering: Ordering[B]): S =
      rest.foldLeft(first)((best, slot) => if ordering.gt(key(slot), key(best)) then slot else best)
  }

  /** The dedup most scrapers use: a screening is the same showing iff it
    * has the same wall-clock time AND the same booking link. */
  val byTimeAndBooking: SameShowing = SameShowing.On(s => (s.dateTime, s.bookingUrl))

  /** The dedup of a feed that sells one slot in several versions under one link
    * (an OmU and a dubbed print at the same time): time, booking link AND format. */
  val byTimeBookingAndFormat: SameShowing = SameShowing.On(s => (s.dateTime, s.bookingUrl, s.format))

  /** The dedup of a venue that lists one slot per hall: time and hall. */
  val byTimeAndRoom: SameShowing = SameShowing.On(s => (s.dateTime, s.room))

  /** The dedup of a venue that lists one slot per hall and version: time, hall and format. */
  val byTimeRoomAndFormat: SameShowing = SameShowing.On(s => (s.dateTime, s.room, s.format))

  /** The dedup of a venue that lists one slot per version: time and format. */
  val byTimeAndFormat: SameShowing = SameShowing.On(s => (s.dateTime, s.format))

  /** The dedup of a listing whose time alone names the showing (its booking links vary or are absent). */
  val byTime: SameShowing = SameShowing.On(_.dateTime)

  /** Dedup on the whole showtime: two are one only when every field agrees. */
  val byWholeShowtime: SameShowing = SameShowing.On(identity)

  /** No dedup: every slot's showtime is kept, a repeated one too. */
  val keepEvery: SameShowing = SameShowing.KeepEvery

  /** How the folded films are ordered: each film with the key it was grouped by. */
  final class MovieOrder[K] private[SlotsToMovies] (private[SlotsToMovies] val arrange: Seq[(K, CinemaMovie)] => Seq[(K, CinemaMovie)])

  object MovieOrder {
    /** The default: by the film's title. */
    def byTitle[K]: MovieOrder[K] = new MovieOrder(_.sortBy(_._2.movie.title))

    /** The films in the order `groupBy` yields their keys — for a scraper whose
      * output was never sorted, so that moving it onto this fold moves nothing. */
    def asGrouped[K]: MovieOrder[K] = new MovieOrder(identity)

    /** By the grouping key (a feed's film id, a film page URL). */
    def byKey[K](using ordering: Ordering[K]): MovieOrder[K] = new MovieOrder(_.sortBy(_._1))
  }

  /**
   * Fold `slots` into [[CinemaMovie]]s, one per distinct `keyOf`.
   *
   * @param slots       the raw per-screening slots (titles already normalised:
   *                    grouping is on the verbatim `keyOf` value).
   * @param keyOf       the group key — each slot's (cleaned) film title, or the
   *                    feed's own film id when the feed has one.
   * @param showtimeOf  build the [[Showtime]] for one slot.
   * @param distinctBy  the dedup key for showtimes within a film (default
   *                    `(dateTime, bookingUrl)`); a film's showtimes are deduped
   *                    by it (first kept) then sorted by time.
   * @param order       the output order (default [[MovieOrder.byTitle]]).
   * @param buildMovie  assemble one [[CinemaMovie]] from a film's key, its
   *                    slots (in encounter order) and its prepared showtimes.
   *                    Called only for films with at least one showtime.
   */
  def fold[S, K](
    slots:      Seq[S],
    keyOf:      S => K,
    showtimeOf: S => Showtime,
    distinctBy: SameShowing = byTimeAndBooking,
    order:      MovieOrder[K] = MovieOrder.byTitle[K]
  )(buildMovie: (K, SlotGroup[S], Seq[Showtime]) => CinemaMovie): Seq[CinemaMovie] =
    foldBlocks(slots, keyOf, (slot: S) => Seq(showtimeOf(slot)), distinctBy, order)((key, group, showtimes) =>
      Some(buildMovie(key, group, showtimes)))

  /** [[fold]] for a scraper whose unit carries any number of showtimes — a
    * film block with its slots, a detail page's schedule, one day's
    * [[CinemaMovie]] being merged across days: a film's showtimes are every
    * unit's, deduped by `distinctBy` and time-sorted as [[fold]]'s are — or that
    * can still refuse a film once its units are in hand (its detail record is
    * missing, it has no title): `buildMovie` returns `None` for a film to drop. */
  def foldBlocks[S, K](
    blocks:      Seq[S],
    keyOf:       S => K,
    showtimesOf: S => Seq[Showtime],
    distinctBy:  SameShowing = byTimeAndBooking,
    order:       MovieOrder[K] = MovieOrder.byTitle[K]
  )(buildMovie: (K, SlotGroup[S], Seq[Showtime]) => Option[CinemaMovie]): Seq[CinemaMovie] =
    order.arrange(blocks.groupBy(keyOf).toSeq.flatMap {
      case (key, first +: rest) =>
        val group     = new SlotGroup(first, rest.toList)
        val showtimes = group
          .flatMap(showtimesOf)
          .pipe(distinctBy.distinct)
          .sortBy(_.dateTime)
        if showtimes.isEmpty then None
        else buildMovie(key, group, showtimes).map(key -> _)
      case (_, _) => None // groupBy makes no empty group
    }).map(_._2)

  /** Merge the same film's [[CinemaMovie]]s — one per day, chunk or listing section — into one per
    * `keyOf`: the first one's film metadata, every one's showtimes deduped by `distinctBy` and
    * time-sorted as [[fold]]'s are; a film left with no showtimes drops out. */
  def mergeMovies[K](
    movies:     Seq[CinemaMovie],
    keyOf:      CinemaMovie => K,
    distinctBy: SameShowing = byTimeAndBooking,
    order:      MovieOrder[K] = MovieOrder.byTitle[K]
  ): Seq[CinemaMovie] =
    foldBlocks(movies, keyOf, _.showtimes, distinctBy, order)((_, group, showtimes) => Some(group.first.copy(showtimes = showtimes)))

  /** The whole fold for a plain listing: one film per title, each [[ScrapedSlot]] a
    * [[Showtime]], the film's poster and page the first its slots carry, nothing else known
    * about it (TMDB enriches the rest downstream). */
  def basic(slots: Seq[ScrapedSlot], cinema: Cinema, distinctBy: SameShowing = byTimeAndBooking): Seq[CinemaMovie] =
    fold(slots, _.title, slot => Showtime(slot.dateTime, slot.bookingUrl, slot.room, slot.format), distinctBy) { (title, group, showtimes) =>
      val facts = ListingFacts.firstStated(group.map(_.facts))
      facts.onto(CinemaMovie(
        movie     = facts.movie(title),
        cinema    = cinema,
        posterUrl = group.flatMap(_.posterUrl).headOption,
        filmUrl   = group.flatMap(_.filmUrl).headOption,
        showtimes = showtimes
      ))
    }

  /** The whole fold for a page of [[FilmPageCard]]s: one film per slug (its first card's title, year and poster, its
    * page `filmUrlOf(slug)`), one showtime per time, no booking link. */
  def byFilmPage(cards: Seq[FilmPageCard], cinema: Cinema, filmUrlOf: String => String): Seq[CinemaMovie] =
    fold(cards, _.filmSlug, card => Showtime(card.dateTime, bookingUrl = None), distinctBy = byTime) { (slug, group, showtimes) =>
      val head = group.first
      CinemaMovie(
        movie     = Movie(head.title, releaseYear = head.year, genres = group.map(_.genres).find(_.nonEmpty).getOrElse(Seq.empty)),
        cinema    = cinema,
        posterUrl = head.posterUrl,
        filmUrl   = Some(filmUrlOf(slug)),
        showtimes = showtimes
      )
    }

  /** The whole fold for a listing of [[SluggedScreening]]s: one film per slug, in the listing's order, titled and genred
    * by its first screening, its poster the first its screenings carry and its page `filmUrlOf(slug)` (none for an
    * empty slug); one showtime per time and booking link unless `distinctBy` says otherwise. */
  def bySlug(screenings: Seq[SluggedScreening], cinema: Cinema, filmUrlOf: String => String,
             distinctBy: SameShowing = byTimeAndBooking): Seq[CinemaMovie] =
    fold(screenings, _.slug, s => Showtime(s.dateTime, s.bookingUrl, s.room), distinctBy, MovieOrder.asGrouped) { (slug, group, showtimes) =>
      val primary = group.first
      CinemaMovie(
        movie     = Movie(title = primary.title, genres = primary.genres),
        cinema    = cinema,
        posterUrl = group.flatMap(_.posterUrl).headOption,
        filmUrl   = Option.when(slug.nonEmpty)(filmUrlOf(slug)),
        showtimes = showtimes
      )
    }

  /** The whole fold for a listing of [[CreditedScreening]]s: one film per title and film page, one showtime per time
    * and booking link, each of the film's facts the first its rows state. */
  def byTitleAndFilmPage(screenings: Seq[CreditedScreening], cinema: Cinema): Seq[CinemaMovie] =
    fold(screenings, s => (s.title, s.filmUrl), s => Showtime(s.dateTime, s.bookingUrl)) { case ((title, filmUrl), group, showtimes) =>
      val facts = ListingFacts.firstStated(group.map(_.facts))
      facts.onto(CinemaMovie(movie = facts.movie(title), cinema = cinema, filmUrl = filmUrl, showtimes = showtimes))
    }
}
