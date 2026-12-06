package services.identity

import models.{FilmId, StoredMovieRecord}

import tools.SpecClock.given

import models.{Cinema, CinemaMovie, Helios, KinoApollo, KinoMuza, Movie, MovieRecord, Multikino, Rialto, Showtime, SourceData, ListingKey}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import java.time.LocalDateTime
import scala.util.Random
import services.identity.vocabulary.ScreeningDays
import services.identity.measures.{Listing, Resolution, ResolverDecision}

/**
 * [[LiveProjectionIndex]] moved step by step is, after every step, the index [[ProjectionIndexing.index]] builds afresh
 * from the same inputs — venues joining and leaving the roster, listings re-scraped, the model taking a listing up or
 * letting it go with no decision of its moving, decisions replaced only where a family moved, stored films written,
 * changed and deleted, two films of one slot title at a venue. `ScopedProjectionEquivalenceSpec` holds the projection
 * built on it to the whole one; this holds the index itself, over inputs that spec's worlds do not reach.
 */
class LiveProjectionIndexSpec extends AnyFlatSpec with Matchers {
  private val SpecYear = tools.SpecClock.latestTitleYear.value
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val start      = LocalDateTime.of(2026, 10, 5, 18, 0)
  private val venues: Seq[Cinema] = Seq(Multikino, Helios, KinoApollo, Rialto, KinoMuza)
  private val titles = Seq(("Lalka", Some(2026), Seq("Maciej Kawalski")), ("Lalka", Some(1968), Seq("Wojciech Has")), ("Lalka 2D", Some(2026), Nil),
    ("Obcy", Some(1979), Nil), ("Diuna", Some(2021), Nil), ("Belle", Some(2013), Seq("Amma Asante")), ("Belle", Some(2021), Nil))

  private def row(rng: Random, cinema: Cinema): CinemaMovie = {
    val (title, year, director) = titles(rng.nextInt(titles.size))
    CinemaMovie(Movie(title, releaseYear = year), cinema, None, Option.when(rng.nextBoolean())(s"https://${cinema.pillName}/$title-$year"), None, Nil,
      director, Seq(Showtime(start.plusHours(rng.nextInt(48).toLong), None)))
  }

  /** A stored film holding slots for some of `listings` — its own, or a same-title fold's — at their venues. */
  private def film(rng: Random, id: String, listings: Seq[ProjectedListing]): StoredMovieRecord = {
    val held = rng.shuffle(listings).take(1 + rng.nextInt(3))
    val data = held.map { l =>
      (normalizer.slotKey(l.listing.cinema, l.listing.cleanTitle): models.Source) -> SourceData(title = Some(l.listing.cleanTitle),
        rawTitle = Some(l.listing.rawTitle), releaseYear = if (rng.nextInt(4) == 0) Some(1990) else l.listing.year,
        director = if (rng.nextInt(4) == 0) Seq("Someone") else l.listing.directors, filmUrl = l.listing.page)
    }.toMap
    StoredMovieRecord("Film", None, MovieRecord(tmdbId = Option.when(rng.nextBoolean())(rng.nextInt(5)), data = data), FilmId(id), Some(s"film$id|"))
  }

  "The index kept between projections" should "be, after every step, the index built afresh from the same inputs" in {
    (1 to 300).foreach { seed =>
      val rng       = new Random(seed)
      val live      = new LiveProjectionIndex(normalizer)
      var programme = venues.map(c => c.displayName -> Seq.fill(1 + rng.nextInt(4))(row(rng, c))).toMap
      var objects   = Map.empty[String, Seq[ProjectedListing]]            // each venue's listing object, kept while unmoved
      var groupOf   = Map.empty[ListingKey, Int]
      var decisions = Map.empty[Int, ResolverDecision]                    // by group: replaced only when the group moved
      var unheld    = Set.empty[ListingKey]
      var stored    = Map.empty[String, StoredMovieRecord]
      (1 to 20).foreach { step =>
        // The world moves.
        rng.nextInt(7) match {
          case 0 => val v = venues(rng.nextInt(venues.size)); programme += v.displayName -> Seq.fill(1 + rng.nextInt(4))(row(rng, v))
          case 1 => programme -= venues(rng.nextInt(venues.size)).displayName               // a venue leaves the roster
          case 2 => val v = venues(rng.nextInt(venues.size)); if (!programme.contains(v.displayName)) programme += v.displayName -> Seq(row(rng, v))
          case 3 => objects.values.flatten.toSeq.sortBy(_.listing.key).headOption.foreach(l => unheld = if (unheld(l.listing.key)) unheld - l.listing.key else unheld + l.listing.key)
          case 4 => objects.values.flatten.toSeq.sortBy(_.listing.key).lastOption.foreach(l => groupOf += l.listing.key -> rng.nextInt(4))
          case 5 =>
            val all = objects.values.flatten.toSeq.sortBy(_.listing.key)
            if (all.nonEmpty) { val id = f"f$step%03d${rng.nextInt(9)}"; stored += id -> film(rng, id, all) }
          case _ => if (stored.nonEmpty) stored -= stored.keys.toSeq.sorted.apply(rng.nextInt(stored.size))
        }
        objects = programme.map { case (venue, rows) =>
          val now = rows.map(cm => ProjectedListing.of(Listing.of(cm.cinema, cm, normalizer), cm))
          venue -> objects.get(venue).filter(_ == now).getOrElse(now)
        }
        val all     = objects.values.flatten.toSeq
        val grouped = all.map(_.listing.key).distinct.groupBy(k => groupOf.getOrElse(k, k.## & 3))
        decisions = grouped.map { case (g, keys) =>
          val members = keys.sorted
          g -> decisions.get(g).filter(_.members == members).getOrElse(
            ResolverDecision(members, Option.when(g % 2 == 0)(g), 0.9, ResolverDecision.Basis.OwnMatch, Nil)())
        }
        val held    = (k: ListingKey) => !unheld(k)
        val counters = FilmIdCounters.of(stored.keys.toSeq.sorted.zipWithIndex.map { case (id, i) => FilmIdCounter(id, i + 1L) }).toOption.get
        live.update(objects.toSeq, objects.values.flatten.map(_.listing.key).filter(held), decisions.values.toSeq, stored.values.toSeq, SpecYear)
        // Now and then a projection writes: a stored film as written, one retired.
        if (rng.nextInt(3) == 0 && stored.nonEmpty) {
          val id      = stored.keys.toSeq.sorted.head
          val written = stored(id)
          live.written(Seq(ProjectedFilm(written.id, 1, written.title, written.year, written.key(normalizer), written.record,
            written.record.data.keys.toSeq.flatMap(s => ListingKey.ofSource(s, written.record.data(s))))), Nil, SpecYear)
        }
        val kept  = live.index(counters)
        val built = ProjectionIndexing.index(all.filter(l => held(l.listing.key)),
          Resolution(decisions.values.toSeq, 0, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map.empty), stored.values.toSeq, counters, normalizer)
        withClue(s"seed $seed, step $step: ") {
          kept.byKey shouldBe built.byKey
          kept.previousOf shouldBe built.previousOf
          kept.listingsOf shouldBe built.listingsOf
          kept.clusters shouldBe built.clusters
          kept.clusterOf shouldBe built.clusterOf
          kept.storedById.keySet shouldBe built.storedById.keySet
        }
      }
    }
  }

  it should "hold a venue's listings as last read, not the read they replaced" in {
    // A scrape reads every venue again into new objects, moved or not. An unmoved listing is no change — but indexed as
    // first read, every venue read since kept a second copy of its listings, showtimes and all, for as long as it ran.
    val live    = new LiveProjectionIndex(normalizer)
    val rows    = Seq(row(new Random(1), Multikino), row(new Random(2), Multikino))
    def read()  = rows.map(cm => ProjectedListing.of(Listing.of(cm.cinema, cm, normalizer), cm))
    val first   = read()
    val decided = first.map(l => ResolverDecision(Seq(l.listing.key), Some(1), 0.9, ResolverDecision.Basis.OwnMatch, Nil)())
    live.update(Seq(Multikino.displayName -> first), first.map(_.listing.key), decided, Nil, SpecYear)
    val again   = read()
    again shouldBe first
    val changes = live.update(Seq(Multikino.displayName -> again), again.map(_.listing.key), decided, Nil, SpecYear)
    changes.listings shouldBe empty
    val byKey   = live.index(FilmIdCounters.empty).byKey
    again.foreach(l => withClue(l.listing.rawTitle)(byKey(l.listing.key) should be theSameInstanceAs l))
  }

  it should "keep a listing's facts before its venue last re-published it with others, not with only its days" in {
    val live  = new LiveProjectionIndex(normalizer)
    val key   = ListingKey.Published(Rialto.displayName, "Belle", None, Nil)
    val first = Listing(Rialto, key, "Belle", "Belle", "Belle", None, Nil, None, None, None)
    def publish(l: Listing, showtimes: Int = 1) = live.update(Seq(Rialto.displayName -> Seq(ProjectedListing(l, 0, showtimes))), Seq(key),
      Seq(ResolverDecision(Seq(key), Some(1), 0.9, ResolverDecision.Basis.OwnMatch, Nil)()), Nil, SpecYear)
    publish(first)
    live.formerly(key) shouldBe None
    val timed = first.copy(runtime = Some(121), originalTitle = Some("竜とそばかすの姫"))
    publish(timed)
    live.formerly(key).map(l => (l.runtime, l.originalTitle)) shouldBe Some((None, None))
    publish(timed, showtimes = 4)   // re-published with more screenings: the facts' last change stands
    live.formerly(key).map(l => (l.runtime, l.originalTitle)) shouldBe Some((None, None))
    publish(timed.copy(poster = Some("https://rialto.example/belle.jpg")))
    live.formerly(key).map(l => (l.runtime, l.poster)) shouldBe Some((Some(121), None))
  }

  it should "name the listings a venue re-published with another poster, days or names — equal, the model's decisions unmoved" in {
    val live    = new LiveProjectionIndex(normalizer)
    val rows    = Seq(row(new Random(1), Multikino), row(new Random(3), Multikino)).distinctBy(_.movie.title)
    def read(poster: String => Option[String]) =
      rows.map(cm => ProjectedListing.of(Listing.of(cm.cinema, cm, normalizer), cm)).map(p => p.copy(listing = p.listing.copy(poster = poster(p.listing.title))))
    val first   = read(_ => None)
    val decided = first.map(l => ResolverDecision(Seq(l.listing.key), Some(1), 0.9, ResolverDecision.Basis.OwnMatch, Nil)())
    live.update(Seq(Multikino.displayName -> first), first.map(_.listing.key), decided, Nil, SpecYear)
    live.republished(Seq(Multikino.displayName -> first)) shouldBe empty      // the same read
    live.republished(Seq(Multikino.displayName -> read(_ => None))) shouldBe empty   // read again, unmoved
    val recut = rows.head.movie.title
    live.republished(Seq(Multikino.displayName -> read(title => Option.when(title == recut)("https://kino.example/new.jpg")))) shouldBe
      first.filter(_.listing.title == recut).map(_.listing.key)
  }

  it should "name none for a lean re-read beside the model's object holding the days the lean read leaves out" in {
    // the projection reads lean rows (no days for a film that bills no stage work); the model's object it adopts holds
    // the full scrape's days: read against each other every tick, every re-read venue looked re-published
    val live    = new LiveProjectionIndex(normalizer)
    val rows    = Seq(row(new Random(1), Multikino))
    val days    = ScreeningDays.of(Seq(start.toLocalDate, start.toLocalDate.plusDays(1)))
    def read(d: ScreeningDays) = rows.map(cm => ProjectedListing.of(Listing.of(cm.cinema, cm, normalizer), cm))
      .map(p => p.copy(listing = p.listing.copy(screenings = d)))
    val adopted = read(days)
    val decided = adopted.map(l => ResolverDecision(Seq(l.listing.key), Some(1), 0.9, ResolverDecision.Basis.OwnMatch, Nil)())
    live.update(Seq(Multikino.displayName -> adopted), adopted.map(_.listing.key), decided, Nil, SpecYear)
    live.republished(Seq(Multikino.displayName -> read(ScreeningDays.None))) shouldBe empty
    live.republished(Seq(Multikino.displayName -> read(ScreeningDays.Unknown))) shouldBe empty
    live.republished(Seq(Multikino.displayName -> read(ScreeningDays.of(Seq(start.toLocalDate))))) shouldBe adopted.map(_.listing.key)
  }

  it should "name each listing by its own key object, not the copies a decision or a stored slot was read with" in {
    // A decision's keys and a stored slot's are read anew from the store: kept as they came, the index held ~4.8 key
    // objects per listing on worker-us.
    val live    = new LiveProjectionIndex(normalizer)
    val rows    = Seq(row(new Random(1), Multikino), row(new Random(2), Helios))
    val read    = rows.map(cm => ProjectedListing.of(Listing.of(cm.cinema, cm, normalizer), cm))
    def copy(k: ListingKey): ListingKey = k match {
      case ListingKey.Native(v, p, r)        => ListingKey.Native(new String(v), new String(p), new String(r))
      case ListingKey.Published(v, r, y, ds) => ListingKey.Published(new String(v), new String(r), y, ds.map(new String(_)))
    }
    val decided = read.map(l => ResolverDecision(Seq(copy(l.listing.key)), Some(1), 0.9, ResolverDecision.Basis.OwnMatch, Nil)())
    val stored  = Seq(film(new Random(3), "f1", read))
    live.update(read.groupBy(_.listing.venue).toSeq, read.map(_.listing.key), decided, stored, SpecYear)
    val index   = live.index(FilmIdCounters.of(Seq(FilmIdCounter("f1", 1L))).toOption.get)
    val own     = read.map(l => l.listing.key -> l.listing.key).toMap
    index.clusterOf.keySet should not be empty
    (index.clusterOf.keysIterator ++ index.clusters.valuesIterator.flatMap(_.members) ++ index.previousOf.keysIterator ++
      index.listingsOf.valuesIterator.flatten).foreach(k => withClue(k)(k should be theSameInstanceAs own(k)))
  }

  it should "re-point a listing when a film written at the same slots now reads otherwise to its pick" in {
    // Two films hold "Lalka" at Multikino; the listing (1968, no director) is on the one whose slot is of its year. That
    // film written again with its slot of another year — same slots (a slot with a page is keyed by it, not its year),
    // same TMDB film — moves the listing to the other.
    val live    = new LiveProjectionIndex(normalizer)
    val listing = CinemaMovie(Movie("Lalka", releaseYear = Some(1968)), Multikino, None, None, None, Nil, Nil, Seq(Showtime(start, None)))
    val read    = Seq(ProjectedListing.of(Listing.of(Multikino, listing, normalizer), listing))
    val at      = normalizer.slotKey(Multikino, read.head.listing.cleanTitle): models.Source
    def film(id: String, year: Int, director: String) = StoredMovieRecord("Lalka", None, MovieRecord(tmdbId = Some(id.last.asDigit),
      data = Map(at -> SourceData(title = Some("Lalka"), rawTitle = Some("Lalka"), releaseYear = Some(year), director = Seq(director),
        filmUrl = Some(s"https://multikino.pl/filmy/lalka-$id")))),
      FilmId(id), Some(s"lalka$id|"))
    val decided  = Seq(ResolverDecision(read.map(_.listing.key), None, 0.9, ResolverDecision.Basis.OwnMatch, Nil)())
    val counters = FilmIdCounters.of(Seq(FilmIdCounter("f1", 1L), FilmIdCounter("f2", 2L))).toOption.get
    var stored   = Map("f1" -> film("f1", 2026, "Maciej Kawalski"), "f2" -> film("f2", 1968, "Wojciech Has"))
    live.update(Seq(Multikino.displayName -> read), read.map(_.listing.key), decided, stored.values.toSeq, SpecYear)
    live.index(counters).previousOf(read.head.listing.key).id shouldBe "f2"
    val rewritten = film("f2", 2025, "Wojciech Has")
    stored += "f2" -> rewritten
    live.written(Seq(ProjectedFilm(rewritten.id, 2, rewritten.title, rewritten.year, rewritten.key(normalizer), rewritten.record, Nil)), Nil, SpecYear)
    live.update(Seq(Multikino.displayName -> read), read.map(_.listing.key), decided, stored.values.toSeq, SpecYear)
    val built = ProjectionIndexing.index(read, Resolution(decided, 0, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map.empty), stored.values.toSeq,
      counters, normalizer)
    built.previousOf(read.head.listing.key).id shouldBe "f1"
    live.index(counters).previousOf shouldBe built.previousOf
  }

  it should "name a listing still published that the writes left on no film, which no take change names" in {
    // the change list holds moves between films only: Multikino's "Lalka", its film retired, is still billed, on none,
    // and no take change says so
    val live    = new LiveProjectionIndex(normalizer)
    val listing = CinemaMovie(Movie("Lalka", releaseYear = Some(2026)), Multikino, None, None, None, Nil, Nil, Seq(Showtime(start, None)))
    val read    = Seq(ProjectedListing.of(Listing.of(Multikino, listing, normalizer), listing))
    val at      = normalizer.slotKey(Multikino, read.head.listing.cleanTitle): models.Source
    val f1      = StoredMovieRecord("Lalka", None, MovieRecord(tmdbId = Some(7), data = Map(at -> SourceData(title = Some("Lalka"),
      rawTitle = Some("Lalka"), releaseYear = Some(2026)))), FilmId("f1"), Some("lalka|"))
    val decided = Seq(ResolverDecision(read.map(_.listing.key), None, 0.9, ResolverDecision.Basis.Vetoed, Nil)())
    live.update(Seq(Multikino.displayName -> read), read.map(_.listing.key), decided, Seq(f1), SpecYear)
    live.unplaced shouldBe empty
    live.written(Nil, Seq(FilmId("f1")), SpecYear) shouldBe empty
    live.unplaced shouldBe Seq(TakeChange.Unplaced(read.head.listing.key, "f1", Some(7)))
    // a quiet write after it names none again
    live.written(Nil, Nil, SpecYear) shouldBe empty
    live.unplaced shouldBe empty
  }

  it should "not name a listing that left its venue's programme, kept only as an identity input, as one left on no film" in {
    // prod 2026-12-06: 16 listings a scrape had just dropped (`Listing.kept`: it left, its title is still billed) were
    // logged "still published, no film" by the deploy tick that retired their stores' slots — none was on the site
    val live    = new LiveProjectionIndex(normalizer)
    val listing = CinemaMovie(Movie("Lalka", releaseYear = Some(2026)), Multikino, None, None, None, Nil, Nil, Seq(Showtime(start, None)))
    val read    = Seq(ProjectedListing.of(Listing.of(Multikino, listing, normalizer), listing))
    val left    = read.map(p => p.copy(listing = p.listing.copy(kept = true)))
    val at      = normalizer.slotKey(Multikino, read.head.listing.cleanTitle): models.Source
    val f1      = StoredMovieRecord("Lalka", None, MovieRecord(tmdbId = Some(7), data = Map(at -> SourceData(title = Some("Lalka"),
      rawTitle = Some("Lalka"), releaseYear = Some(2026)))), FilmId("f1"), Some("lalka|"))
    val decided = Seq(ResolverDecision(read.map(_.listing.key), None, 0.9, ResolverDecision.Basis.Vetoed, Nil)())
    live.update(Seq(Multikino.displayName -> read), read.map(_.listing.key), decided, Seq(f1), SpecYear)
    live.update(Seq(Multikino.displayName -> left), left.map(_.listing.key), decided, Seq(f1), SpecYear)
    live.written(Nil, Seq(FilmId("f1")), SpecYear) shouldBe empty
    live.unplaced shouldBe empty
  }

  it should "hold a listing read again under the new read's key object, in every map, not the first read's" in {
    // A venue read again — or a listing taken as the identity model's object — is an equal listing with another key
    // object. Each map kept the key it was first given: worker-us grew to ~2.6 key objects per listing.
    val live  = new LiveProjectionIndex(normalizer)
    val rows  = Seq(row(new Random(1), Multikino), row(new Random(2), Multikino))
    def read() = rows.map(cm => ProjectedListing.of(Listing.of(cm.cinema, cm, normalizer), cm))
    val first = read()
    val decided = first.map(l => ResolverDecision(Seq(l.listing.key), Some(1), 0.9, ResolverDecision.Basis.OwnMatch, Nil)())
    val stored  = Seq(film(new Random(3), "f1", first))
    live.update(Seq(Multikino.displayName -> first), first.map(_.listing.key), decided, stored, SpecYear)
    val again = read()
    live.update(Seq(Multikino.displayName -> again), again.map(_.listing.key), decided, stored, SpecYear)
    val index = live.index(FilmIdCounters.of(Seq(FilmIdCounter("f1", 1L))).toOption.get)
    val own   = again.map(l => l.listing.key -> l.listing.key).toMap
    (index.byKey.keysIterator ++ index.clusterOf.keysIterator ++ index.clusters.valuesIterator.flatMap(_.members) ++
      index.previousOf.keysIterator ++ index.listingsOf.valuesIterator.flatten).foreach(k => withClue(k)(k should be theSameInstanceAs own(k)))
  }

  it should "keep its stored films as they are when the cache hands back the same records in new wrappers" in {
    // `MovieCache.snapshot` wraps every record it holds anew on each call. Each film taken as the new wrapper rebuilt the
    // whole id map every projection — a structure that lives until the next one, minutes on worker-us: promoted, each time.
    val live    = new LiveProjectionIndex(normalizer)
    val rows    = Seq(row(new Random(1), Multikino), row(new Random(2), Helios))
    val read    = rows.map(cm => ProjectedListing.of(Listing.of(cm.cinema, cm, normalizer), cm))
    val decided = read.map(l => ResolverDecision(Seq(l.listing.key), Some(1), 0.9, ResolverDecision.Basis.OwnMatch, Nil)())
    val stored  = film(new Random(3), "f1", read)
    val counters = FilmIdCounters.of(Seq(FilmIdCounter("f1", 1L))).toOption.get
    live.update(read.groupBy(_.listing.venue).toSeq, read.map(_.listing.key), decided, Seq(stored), SpecYear)
    val before  = live.index(counters).storedById
    val changes = live.update(read.groupBy(_.listing.venue).toSeq, read.map(_.listing.key), decided, Seq(stored.copy()), SpecYear)
    changes.films shouldBe empty
    live.index(counters).storedById should be theSameInstanceAs before
  }
}
