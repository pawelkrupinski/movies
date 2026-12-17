package tools

import tools.SpecClock.given

import models.{ArchivedScrape, Cinema, CinemaMovie, Movie, Showtime, SuccessfulScrape}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.{Instant, LocalDateTime}
import scala.util.Random
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.ThePoint.thePoint

/**
 * The slice the fast convergence leg replays. Worth its own spec because the sample
 * has to be a corpus in the same sense the whole one is — the leg runs the identical
 * fixpoint, no-loss and production-band assertions over it, and any of them will
 * misfire on a slice that is subtly malformed rather than merely smaller.
 */
class CorpusSampleSpec extends AnyFlatSpec with Matchers {

  private def film(cinema: Cinema, title: String) = CinemaMovie(
    Movie(title), cinema, None, None, None, Nil, Nil,
    Seq(Showtime(LocalDateTime.of(2026, 8, 2, 18, 0), None, None, Nil)))

  private def venue(cinema: Cinema, titles: String*) = ArchivedScrape(
    cinema      = cinema,
    city        = Some("Poznań"),
    lastSuccess = Some(SuccessfulScrape(at = Instant.parse("2026-08-01T06:00:00Z"),
                                        listingComplete = true, films = titles.map(film(cinema, _)))),
    lastBarren  = None)

  private val corpus = Seq(
    venue(models.Helios,    "Diuna", "Arco",   "Brzezina"),
    venue(models.Multikino, "DIUNA", "Zawodowcy"))

  "filmKeys" should "collapse every spelling of a film to one entry" in {
    // "Diuna" and "DIUNA" are one film — sampling them separately would waste a pick
    // and, worse, could take one venue's copy and leave the other's behind.
    thePoint {
      CorpusSample.filmKeys(corpus, titleNormalizer) should contain theSameElementsAs
        Seq("diuna", "arco", "brzezina", "zawodowcy")
    }
  }

  "pick" should "take the whole universe when it is smaller than the sample" in {
    thePoint {
      CorpusSample.pick(corpus, 100, new Random(1), titleNormalizer) should have size 4
    }
  }

  it should "take exactly the requested number when the universe is larger" in {
    thePoint {
      CorpusSample.pick(corpus, 2, new Random(1), titleNormalizer) should have size 2
    }
  }

  /** A wide release reaches thousands of venues: one presale drawn into the US sample
   *  carried 96% of its showtimes and left the other 99 films a sliver. The draw keeps
   *  such a film — it is a shape worth replaying — but from a bounded number of venues,
   *  so no single pick decides how big the night's sample is. */
  private val wide = models.Cinema.all.distinct.take(30).map(venue(_, "Doomsday"))

  "draw" should "keep a wide release but from no more than the venue cap" in {
    val sample = CorpusSample.draw(wide ++ corpus, 100, new Random(7), titleNormalizer, maxVenuesPerFilm = 3)

    thePoint {
      sample.flatMap(_.films.map(_.movie.title)).count(_ == "Doomsday") shouldBe 3
      sample.count(_.films.exists(_.movie.title == "Doomsday")) shouldBe 3
    }
  }

  it should "leave a film under the cap at every venue that reports it" in {
    val sample = CorpusSample.draw(wide ++ corpus, 100, new Random(7), titleNormalizer, maxVenuesPerFilm = 3)

    thePoint {
      sample.flatMap(_.films.map(_.movie.title)).filter(_.equalsIgnoreCase("diuna")) should
        contain theSameElementsAs Seq("Diuna", "DIUNA")
    }
  }

  /** A decorated listing is the same film as its bare title, and production resolves it
   *  through that bare title's row. Poland's sample, 2026-09-25 (recording 36163767493):
   *  "DKF ŻAK: Do utraty tchu", "KOK - Rozważna i romantyczna", "Hot Spot - Kino Konesera -
   *  24. FFOL", "Nocni pasażerowie | Festiwal Kina Krajów Portugalskojęzycznych Maré" and
   *  "Najlepsze z Najgorszych: Atak potworków" were drawn without their bare titles, so the
   *  replay could not fold them while production's baseline counted them resolved — eight
   *  films apart on tmdbId, outside the band, with no code at fault. */
  it should "bring a drawn film's bare and decorated spellings along with it" in {
    val decorated = Seq(
      venue(models.Helios,    "DKF ŻAK: Do utraty tchu"),
      venue(models.Multikino, "Do utraty tchu", "Arco", "Brzezina", "Zawodowcy"))
    val draws = (0 until 40).map(seed => CorpusSample.draw(decorated, 1, new Random(seed), titleNormalizer)
      .flatMap(_.films.map(_.movie.title)).toSet)

    thePoint {
      draws.filter(_.contains("DKF ŻAK: Do utraty tchu")) should not be empty
      all(draws.filter(t => t.contains("DKF ŻAK: Do utraty tchu") || t.contains("Do utraty tchu"))) should
        contain allOf ("DKF ŻAK: Do utraty tchu", "Do utraty tchu")
    }
  }

  it should "drop a venue the cap left without films" in {
    thePoint {
      CorpusSample.draw(wide, 100, new Random(7), titleNormalizer, maxVenuesPerFilm = 3) should have size 3
    }
  }

  it should "draw the same venues for the same seed" in {
    def venuesOf(seed: Long) =
      CorpusSample.draw(wide ++ corpus, 100, new Random(seed), titleNormalizer, maxVenuesPerFilm = 3).map(_.cinema)

    thePoint {
      venuesOf(11) shouldBe venuesOf(11)
    }
  }

  /** Sampled by FILM: a picked film arrives from EVERY cinema that reports it, spelt
   *  however each spells it. Picking listings instead would usually take one venue's
   *  copy and lose the cross-venue fold that makes the corpus interesting. */
  "trim" should "keep every venue's listing of a sampled film" in {
    val trimmed = CorpusSample.trim(corpus, Set("diuna"), titleNormalizer)

    thePoint {
      trimmed.map(_.cinema) should contain theSameElementsAs Seq(models.Helios, models.Multikino)
      trimmed.flatMap(_.films.map(_.movie.title)) should contain theSameElementsAs Seq("Diuna", "DIUNA")
    }
  }

  // A venue left with nothing must DROP OUT, not linger empty: the no-loss assertion
  // compares the cinemas the archive holds against the cinemas the read model emits,
  // and an empty row would claim a cinema that has nothing to emit.
  it should "drop a venue whose every film was left out" in {
    thePoint {
      CorpusSample.trim(corpus, Set("zawodowcy"), titleNormalizer).map(_.cinema) shouldBe Seq(models.Multikino)
    }
  }

  // The slice has to stay a faithful corpus — the replay reads the scrape instant and
  // the completeness flag off these rows and renders against them.
  it should "carry each row's scrape instant and completeness through untouched" in {
    val trimmed = CorpusSample.trim(corpus, Set("diuna"), titleNormalizer).head

    thePoint {
      trimmed.lastSuccess.map(_.at)              shouldBe Some(Instant.parse("2026-08-01T06:00:00Z"))
      trimmed.lastSuccess.map(_.listingComplete) shouldBe Some(true)
      trimmed.city                               shouldBe Some("Poznań")
    }
  }

  it should "keep the showtimes of the films it keeps" in {
    thePoint {
      CorpusSample.trim(corpus, Set("arco"), titleNormalizer).flatMap(_.films.flatMap(_.showtimes)) should have size 1
    }
  }

  /** The join to production. Prod keys a film by its FOLDED display title, which no
   *  cinema necessarily wrote; what both sides can derive from the same (cinema, title)
   *  is the SLOT KEY, so the baseline is taken by matching those — one key per venue
   *  spelling, so a prod row is found whichever venue's wording it folded under. */
  "slotKeysOf" should "return one slot key per venue spelling of the sampled films" in {
    thePoint {
      CorpusSample.slotKeysOf(corpus, Set("diuna"), titleNormalizer) should
        contain theSameElementsAs Seq("Helios Posnania␟diuna", "Multikino Stary Browar␟diuna")
    }
  }

  /** Two venues shouting a title differently still key alike, but a DECORATED listing
   *  keys on its own decoration — which is why the key has to come from
   *  `TitleNormalizer.slotKey` rather than from anything this object spells out. */
  it should "key a decorated listing under its own spelling" in {
    thePoint {
      CorpusSample.slotKeysOf(Seq(venue(models.Helios, "Diuna (dubbing)")), Set("diunadubbing"), titleNormalizer) shouldBe
        Set("Helios Posnania␟diunadubbing")
    }
  }

  it should "return nothing for a film that was not sampled" in {
    thePoint {
      CorpusSample.slotKeysOf(corpus, Set("arco"), titleNormalizer) shouldBe Set("Helios Posnania␟arco")
      CorpusSample.slotKeysOf(corpus, Set.empty, titleNormalizer) shouldBe empty
    }
  }
}
