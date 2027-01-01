package views

import tools.costs.MeasuresPerformance
import controllers.FilmSchedules
import testsupport.TestMessages.given

import controllers.{CaffeineFilmCardFragments, CinemaShowtimes, FilmCardFragments, FilmSchedule}
import models.{Cinema, City, CitySlug, ImdbId, Movie, MovieRecord, Showtime, TmdbId}
import services.readmodel.TestReadModel
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.costs.AllocationMeter

import java.time.LocalDate

/**
 * A listing re-rendered with its films unchanged writes their cards from
 * [[CaffeineFilmCardFragments]] instead of rendering them again — byte for byte the
 * page an uncached render produces, and a fresh card the moment anything it shows moves.
 */
class FilmCardFragmentsSpec extends AnyFlatSpec with Matchers {

  private given city: City = models.Country.Poland.bySlug.get(CitySlug("poznan")).getOrElse(fail("no city 'poznan'"))
  private val day = LocalDate.of(2026, 5, 13)
  private val cinemas = Cinema.all.distinct.filter(c => City.forCinema(c).contains(city)).take(6)

  private def film(n: Int, firstHour: Int = 10, imdb: Double = 7.1, cinemas: Seq[Cinema] = cinemas): FilmSchedule = FilmSchedules.of(Movie(s"Film $n", Some(110)), day, posterUrl = Some(s"https://image.example/$n.jpg"),
    cast = Seq("Actor One", "Actor Two"), director = Seq("A Director"),
    cinemaFilmUrls = cinemas.take(2).map(c => c -> s"https://kino.example/film-$n"),
    showings = (0 until 4).map { d =>
      val date = day.plusDays(d.toLong)
      date -> cinemas.map(c => CinemaShowtimes(c, (0 until 5).map(s =>
        Showtime(date.atTime(firstHour + s * 2, 15), Some(s"https://kino.example/book?film=$n&date=$date&id=${n * 100 + s}"), None, Nil))))
    },
    resolved = Some(TestReadModel.resolved(s"Film $n", Some(2026), MovieRecord(imdbId = Some(ImdbId(s"tt$n")), imdbRating = Some(imdb)))),
    slug = Some(s"film-$n"))

  private def listing(films: Seq[FilmSchedule], fragments: FilmCardFragments): String =
    views.html._filmCards(films)(using city, summon, fragments).body

  "a listing rendered through the card cache" should "be byte for byte the uncached page" in {
    val films = (0 until 3).map(film(_))
    val uncached = listing(films, FilmCardFragments.Uncached)
    val cache = new CaffeineFilmCardFragments(CaffeineFilmCardFragments.DefaultMaxBytes)
    listing(films, cache) shouldBe uncached
    listing(films, cache) shouldBe uncached          // ...and again, from the cache
    cache.occupancy.hitRatio.get shouldBe 0.5
  }

  it should "render a card again the moment its showings change, and only that card" in {
    val cache = new CaffeineFilmCardFragments(CaffeineFilmCardFragments.DefaultMaxBytes)
    val before = listing(Seq(film(TmdbId(1).value), film(TmdbId(2).value)), cache)
    val moved  = Seq(film(TmdbId(1).value), film(TmdbId(2).value, firstHour = 11))
    val after  = listing(moved, cache)
    after should not be before
    after shouldBe listing(moved, FilmCardFragments.Uncached)
    cache.occupancy.entries shouldBe 3               // film 1 reused, film 2 rendered twice
  }

  it should "render a card again when only its metadata moves — a rating, not a showtime" in {
    val cache = new CaffeineFilmCardFragments(CaffeineFilmCardFragments.DefaultMaxBytes)
    listing(Seq(film(TmdbId(1).value)), cache)
    val rerated = Seq(film(TmdbId(1).value, imdb = 8.4))
    listing(rerated, cache) shouldBe listing(rerated, FilmCardFragments.Uncached)
    cache.occupancy.entries shouldBe 2
  }

  // An empty card weighed 0, and Caffeine never evicts a zero-weight entry: each pinned its key —
  // the film's whole schedule — for the life of the process.
  it should "evict empty cards too, so a byte bound bounds what the keys pin" in {
    val cache = new CaffeineFilmCardFragments(maxBytes = 10L * tools.BoundedCache.MinEntryOverhead)
    (0 until 200).foreach(n => cache.fragment(FilmCardFragments.Key(city.slug, "pl", film(TmdbId(n).value)))(""))
    cache.heldEntries should be <= 10L
  }

  /** The cards written gzipped, as a listing's body goes out — what the cache replaces
   *  is their rendering; the bytes still have to be written. */
  private def cardsBody(films: Seq[FilmSchedule], fragments: FilmCardFragments) =
    controllers.ResponseBody.html(views.html._filmCards(films)(using city, summon, fragments)).gzipped

  it should "write an unchanged film's card for a fraction of what rendering it costs" taggedAs MeasuresPerformance in {
    val films = (0 until 150).map(film(_))
    val cache = new CaffeineFilmCardFragments(CaffeineFilmCardFragments.DefaultMaxBytes)
    for _ <- 1 to 3 do { cardsBody(films, FilmCardFragments.Uncached); cardsBody(films, cache) }   // warm, and fill
    val rendered = AllocationMeter.once(cardsBody(films, FilmCardFragments.Uncached))
    val reused   = AllocationMeter.once(cardsBody(films, cache))
    withClue(s"rendered ${rendered / 1024} KB, from the cache ${reused / 1024} KB: ")(reused should be < rendered / 4)
  }

  // A Java string holds one byte per char until its first char outside Latin-1, then two
  // for all of it — and a kept card is that string. An English card's one such char was
  // the hide button's literal ✕, which doubled every card the cache holds on a
  // non-Polish host; the entity renders the same glyph.
  it should "hold an English card at one byte per char" in {
    val london   = models.Country.UnitedKingdom.bySlug.get(CitySlug("london")).getOrElse(fail("no city 'london'"))
    val venues   = Cinema.all.distinct.filter(c => City.forCinema(c).contains(london)).take(6)
    val card = views.html._filmCards(Seq(film(TmdbId(1).value, cinemas = venues)))(using london, testsupport.TestMessages.forLang("en"),
      FilmCardFragments.Uncached).body
    card.filter(_ > 0xFF).distinct.map(c => f"U+${c.toInt}%04X") shouldBe empty
  }
}
