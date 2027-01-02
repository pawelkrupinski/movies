package views

import models.StoredMovieRecord

import tools.SpecClock.given

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime
import models.{CinemaShowing, Filmweb, Multikino, MovieRecord, Showtime, Source, SourceData}
import services.movies.SingleCountryNormalizer.titleNormalizer
import testsupport.RootUrls.given

/**
 * The `movies` collection now keys every cinema slot by `CinemaShowing(cinema,
 * sanitize(title))` — a venue holds one slot per genuinely-distinct SHOWN title
 * (the same film listed under its Polish title and its original/transliterated
 * title at once), each with its own showtimes/synopsis. The read-model card
 * split keys on that per-title `titleKey`. The debug views must reflect that
 * production shape:
 *
 *  - the details breakdown iterates the actual cinema SLOTS, so a slot keyed by
 *    `CinemaShowing` still renders (a `Cinema.all` walk that looks up a BARE
 *    `Cinema` key misses every production slot), and a venue with two title
 *    slots shows BOTH;
 *  - the table's cinema-count column surfaces the slot count when it exceeds the
 *    distinct-cinema count, so the split is visible at a glance.
 *
 * (Decoration variants like "… - dubbing" canonicalise to the same `titleKey`
 * and so share a slot — the split is for shown titles that differ in WORDS.)
 */
class DebugViewPerTitleSlotSpec extends AnyFlatSpec with Matchers {

  private given city: models.City = models.Poznan
  private val now = LocalDateTime.parse("2026-06-10T12:00") // the view renders it as-is; no clock reads it

  // One film, two genuinely-distinct shown titles at the same venue — its
  // original title and its Polish title — so the two slot keys differ.
  private val originalTitle = "The Substance"
  private val polishTitle   = "Substancja"
  private val original = titleNormalizer.slotKey(Multikino, originalTitle)
  private val polish   = titleNormalizer.slotKey(Multikino, polishTitle)

  private def slot(title: String): SourceData =
    SourceData(title = Some(title), showtimes = Seq(Showtime(now.plusHours(2), None, None, Nil)))

  private def detailsOf(data: Map[Source, SourceData]): String =
    views.html.debugDetails(polishTitle, Some(2024), MovieRecord(data = data), titleNormalizer, latestYear = tools.SpecClock.latestTitleYear, now = tools.SpecClock.Pinned.instant()).body

  "debugDetails" should "render a cinema slot keyed by CinemaShowing (the production shape)" in {
    val html = detailsOf(Map[Source, SourceData](original -> slot(originalTitle)))

    html should include ("Multikino")
    html should include (originalTitle)
  }

  it should "render every per-title slot a single venue holds, each with its slot key" in {
    val html = detailsOf(Map[Source, SourceData](
      original -> slot(originalTitle),
      polish   -> slot(polishTitle),
    ))

    html should include (originalTitle)
    html should include (polishTitle)
    // Both per-title slot keys (`titleKey`) are surfaced so the split is legible.
    original.titleKey should not be polish.titleKey
    html should include (original.titleKey)
    html should include (polish.titleKey)
  }

  it should "render the Filmweb source slot's enrichment (originalTitle, director, genres, synopsis)" in {
    // Filmweb is a full content source now, not just a URL+rating — its per-source
    // slot must be legible in /debug so a Filmweb-only row's contributed metadata
    // is visible.
    val html = detailsOf(Map[Source, SourceData](
      Filmweb -> SourceData(
        originalTitle = Some("Hateshinaki Scarlet"),
        director      = Seq("Mamoru Hosoda"),
        genres        = Seq("Anime", "Fantasy"),
        synopsis      = Some("Księżniczka, która przekracza granice czasu.")
      )
    ))
    html should include ("Filmweb")
    html should include ("Hateshinaki Scarlet")
    html should include ("Mamoru Hosoda")
    html should include ("Anime")
    html should include ("Księżniczka, która przekracza granice czasu.")
  }

  "debug table row" should "show the per-title slot count when a venue holds several" in {
    val row = StoredMovieRecord.synthesised(
      title = polishTitle, year = Some(2024),
      record = MovieRecord(data = Map[Source, SourceData](
        original -> slot(originalTitle),
        polish   -> slot(polishTitle),
      )), services.movies.SingleCountryNormalizer.titleNormalizer)
    val html = views.html.debugCorpus(controllers.DebugCorpusTable.of(Seq(row), titleNormalizer, testsupport.RootUrls.siteUrls), titleNormalizer, current = models.Country.Poland).body

    // One distinct cinema (the sort key stays the cinema count) …
    html should include ("""data-cinemas="1"""")
    // … but two per-title slots, surfaced alongside.
    html should include ("(2)")
  }
}
