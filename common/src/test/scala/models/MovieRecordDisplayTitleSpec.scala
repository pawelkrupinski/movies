package models

import tools.SpecClock.given

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer.titleNormalizer
import tools.ThePoint.thePoint

/**
 * `MovieRecord.displayTitle` — deterministic, scrape-order-independent choice
 * of the user-visible title across the spellings several cinemas (and TMDB)
 * report for one merged film. Three steps:
 *   A. dominant clean form (most cinema votes) settles identity;
 *   B. TMDB's Polish title wins when it shares that clean key (canonical casing);
 *   C. otherwise the cinema spelling ladder picks.
 *
 * Each case fails before the order-independent rewrite (the old tiebreak keyed
 * off lexicographic order of the canonical, which picked the over-capitalised
 * "Drzewo Magii", the de-accented "Diabel", and a minority typo).
 */
class MovieRecordDisplayTitleSpec extends AnyFlatSpec with Matchers {

  "displayTitle" should "prefer TMDB's Polish title when it agrees on identity with the cinemas" in {
    // Two cinemas disagree only on casing of a common noun; TMDB carries the
    // correct lowercase form. The old lexicographic tiebreak picked the
    // over-capitalised "Drzewo Magii".
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("Drzewo Magii")),
      KinoApollo -> SourceData(title = Some("Drzewo magii")),
      Tmdb       -> SourceData(title = Some("Drzewo magii"))
    ))
    thePoint {
      record.displayTitle("Drzewo magii", titleNormalizer) shouldBe "Drzewo magii"
    }
  }

  it should "ignore a TMDB title that resolved to a DIFFERENT clean key (mis-resolution)" in {
    // TMDB picked the wrong film — its clean key doesn't match what the cinemas
    // advertise — so we must keep the cinema title, not overwrite it.
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("Drzewo magii")),
      Tmdb      -> SourceData(title = Some("Some Other Movie"))
    ))
    thePoint {
      record.displayTitle("Drzewo magii", titleNormalizer) shouldBe "Drzewo magii"
    }
  }

  it should "name the row by the dominant clean form, dropping a minority misspelling" in {
    // Two cinemas spell it right, one ships a typo with a different clean key;
    // the typo must not win. The old ladder sorted lexicographically and picked
    // the typo "Wokna" ('k' < 'n').
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino           -> SourceData(title = Some("Wonka")),
      KinoApollo          -> SourceData(title = Some("Wonka")),
      CinemaCityWroclavia -> SourceData(title = Some("Wokna"))
    ))
    thePoint {
      record.displayTitle("Wonka", titleNormalizer) shouldBe "Wonka"
    }
  }

  it should "keep the diacritic spelling in the cinema fallback (no TMDB)" in {
    // Same clean key (ł folds to l), no TMDB to canonicalise — the ladder's
    // diacritic axis must keep "Diabeł" over a scraper-flattened "Diabel".
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino  -> SourceData(title = Some("Diabeł")),
      KinoApollo -> SourceData(title = Some("Diabel"))
    ))
    thePoint {
      record.displayTitle("Diabel", titleNormalizer) shouldBe "Diabeł"
    }
  }

  it should "reject a malformed ALL-CAPS TMDB title and keep the cinema spelling" in {
    // TMDB's Polish title is ALL-CAPS ("ALL YOU NEED IS KILL") — worse than the
    // mixed-case form every cinema advertises. The defect guard must reject it.
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino  -> SourceData(title = Some("All You Need Is Kill")),
      KinoApollo -> SourceData(title = Some("All You Need Is Kill")),
      Tmdb       -> SourceData(title = Some("ALL YOU NEED IS KILL"))
    ))
    thePoint {
      record.displayTitle("All You Need Is Kill", titleNormalizer) shouldBe "All You Need Is Kill"
    }
  }

  it should "reject a TMDB title carrying edge junk and keep the cinema spelling" in {
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("Zaproszenie")),
      Tmdb      -> SourceData(title = Some("Zaproszenie."))
    ))
    thePoint {
      record.displayTitle("Zaproszenie", titleNormalizer) shouldBe "Zaproszenie"
    }
  }

  it should "reject a double-spaced TMDB title and keep the cinema spelling" in {
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino  -> SourceData(title = Some("Super Mario Galaxy Film")),
      KinoApollo -> SourceData(title = Some("Super mario galaxy film")),
      Tmdb       -> SourceData(title = Some("Super Mario  Galaxy Film"))
    ))
    thePoint {
      record.displayTitle("Super Mario Galaxy Film", titleNormalizer) shouldBe "Super Mario Galaxy Film"
    }
  }

  it should "fall back to cleanTitle when no cinema is scraping yet" in {
    val record = MovieRecord(data = Map[Source, SourceData](Imdb -> SourceData()))
    thePoint {
      record.displayTitle("Anchor Title", titleNormalizer) shouldBe "Anchor Title"
    }
  }
  it should "take a venue's LEAST-decorated spelling as its one vote, not its alphabetically last" in {
    // Kino Sfinks lists one film three ways: plain, as its senior club, and as its
    // cheap-Tuesday promo. A venue has ONE vote, and it used to be whichever spelling
    // sorted last ("Tani wtorek: …"), which then outvoted the plain spelling of a
    // second cinema and named the whole row after a price promotion.
    val record = MovieRecord(data = Map[Source, SourceData](
      CinemaShowing(KinoSfinks, "robinhoodkonieclegendy")                          -> SourceData(title = Some("Robin hood. Koniec legendy")),
      CinemaShowing(KinoSfinks, "filmowyklubsenioraiseniorkirobinhoodkonieclegendy") -> SourceData(title = Some("Filmowy Klub Seniora i Seniorki: Robin hood. Koniec legendy")),
      CinemaShowing(KinoSfinks, "taniwtorekrobinhoodkonieclegendy")                -> SourceData(title = Some("Tani wtorek: Robin hood. Koniec legendy")),
      KinoApollo                                                                   -> SourceData(title = Some("Tani wtorek: Robin hood. Koniec legendy"))
    ))
    thePoint {
      record.displayTitle("Robin hood. Koniec legendy", titleNormalizer) shouldBe "Robin hood. Koniec legendy"
    }
  }

  it should "never keep a bracketed year the card already shows beside the title" in {
    // Vue lists "… and Snakes (2023)", Lonsdale "… & Snakes": a 1-vs-1 vote whose
    // tie-break picked Vue's spelling, year and all — "… (2023) (2023)" on the card.
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino  -> SourceData(title = Some("The Hunger Games: The Ballad of Songbirds and Snakes (2023)")),
      KinoApollo -> SourceData(title = Some("The Hunger Games: The Ballad of Songbirds & Snakes")),
      Tmdb       -> SourceData(title = Some("The Hunger Games: The Ballad of Songbirds & Snakes"), releaseYear = Some(2023))
    ))
    thePoint {
      record.displayTitle("thehungergamestheballadofsongbirdssnakes", titleNormalizer) should not include "2023"
    }
  }

  it should "keep a bracketed year that is NOT the year the card shows" in {
    // Only the shown year is redundant; a different one is the venue's own information.
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("Nosferatu (1922)")),
      Tmdb      -> SourceData(releaseYear = Some(2024))
    ))
    thePoint {
      record.displayTitle("nosferatu", titleNormalizer) shouldBe "Nosferatu (1922)"
    }
  }

  it should "drop the shown year from a lone spelling too" in {
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("It (1990)"), releaseYear = Some(1990))
    ))
    thePoint {
      record.displayTitle("it", titleNormalizer) shouldBe "It"
    }
  }
}
