package services.movies

import services.evidence.LatestTitleYear
import models.StringPool

import services.titles.TitleNormalizer

import models.{Cinema, Country, SourceData}
import tools.{CorpusFixture, FixtureTestWiring}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** One venue's listing of a film, as the corpus-shape specs read it: the venue, the title it
 *  published, the slot the pipeline builds of it, and the title the listing's searches start from. */
final case class CorpusListing(cinema: Cinema, raw: String, slot: SourceData, cleanTitle: String)

/** A corpus the shape specs hold to their rules — named, in its country, read through that
 *  country's title rules. `listings` is built once, on first use, so a spec that cancels for an
 *  absent corpus, or one filtered to another country, never pays for it. */
final class ListingCorpus(val label: String, val country: Country, read: TitleNormalizer => Seq[CorpusListing]) {
  /** One normalizer per corpus: each instance compiles the country's rules and fills its own memos. */
  val normalizer: TitleNormalizer = TitleNormalizer.forCountry(country)
  lazy val listings: Seq[CorpusListing] = read(normalizer)
  /** The query a TMDB / IMDb title search for `listing` sends (`MovieService`'s `searchQuery(cleanTitle)`). */
  def query(listing: CorpusListing): String = normalizer.searchQuery(listing.cleanTitle)
}

/**
 * Every corpus a structural corpus spec reads, one per source:
 *
 *  - the Polish fixture boot (`08-06-2026`): each cinema slot of every film the booted pipeline
 *    built, detail-page fields included;
 *  - each country's RECORDED corpus (`cinema-scrapes-<cc>.json.gz`, the recorder's
 *    `scrape-fixtures-<cc>` artifact): what every client's parser handed the pipeline, each listing
 *    built into its slot by the production [[CinemaSlotBuilder]]. Read from
 *    `KINOWO_IDENTITY_CORPUS_DIR` when it holds the country's file, else from
 *    `test/resources/fixtures/corpus` — where a convergence leg restores its own country's (no
 *    country's is checked in) — else the PINNED recording's, fetched (`PinnedCorpus`) unless
 *    `KINOWO_E2E_FETCH_PINNED` is off. A cached recording is read only on opt-in ([[NewestRecordingFlag]]).
 */
object ListingCorpora {

  val FixtureBootLabel = "fixture boot 08-06-2026"

  def fixtureBoot(wiring: => FixtureTestWiring)(using LatestTitleYear): ListingCorpus =
    new ListingCorpus(FixtureBootLabel, Country.Poland, normalizer =>
      ScheduleCorpusText.recordsByFilmId(wiring).values.toSeq.distinct.flatMap(_.cinemaData.toSeq).map { case (cinema, slot) =>
        val raw = slot.rawTitle.orElse(slot.title).getOrElse("")
        CorpusListing(cinema, raw, slot, normalizer.listingTitle(cinema, raw)._1)
      })

  /** The test-name label of `country`'s recorded corpus — what `-z recorded:<cc>` selects. */
  def recordedLabel(country: Country): String = s"recorded:${country.code}"

  /** A recorded corpus file and where it came from, said in the test's output so a result names its data. */
  final case class RecordedFile(path: Path, origin: String)

  val NewestRecordingFlag = "KINOWO_E2E_NEWEST_RECORDING"

  /** Where `country`'s recorded corpus is, if anywhere: `KINOWO_IDENTITY_CORPUS_DIR`, else the corpus directory a leg
   *  restored into (`restoredIn`; nothing is checked in). Only with `newestCached` (`KINOWO_E2E_NEWEST_RECORDING=1`) also the newest recording the identity
   *  tools fetched into their cache, so a local run can sweep a country no other source holds; the
   *  origin then names the run, because Main's e2e rows never read such a recording. */
  def recordedPath(country: Country, corpusDirectory: Option[Path], identityCache: Option[Path], newestCached: Boolean,
                   pinned: => Option[Path] = None, restoredIn: Path = CorpusFixture.CorpusDirectory): Option[RecordedFile] = {
    val file = CorpusFixture.pathFor(country.code).getFileName
    val named = corpusDirectory.map(dir => RecordedFile(dir.resolve(file), "KINOWO_IDENTITY_CORPUS_DIR"))
    val restored = RecordedFile(CorpusFixture.pathIn(restoredIn, country.code), s"restored in $restoredIn (a convergence leg's own recording)")
    // after the restored file, so a leg judges its own recording; `pinned` runs only when neither it nor a named directory holds one
    lazy val fetched = pinned.map(dir => RecordedFile(dir.resolve(file), "pinned recording (scripts/ci/pinned-corpus.sh: what Main's e2e (recorded) row reads)"))
    val cached = if newestCached then identityCache.toSeq.flatMap(cachedCorpora).map { corpus =>
      val run = corpus.getParent.getParent.getParent.getParent.getParent.getFileName
      RecordedFile(corpus.resolve(file), s"newest cached recording, run $run ($NewestRecordingFlag; NOT what the gate reads)")
    } else Nil
    (named.toSeq ++ Seq(restored)).find(found => Files.exists(found.path))
      .orElse(fetched.filter(found => Files.exists(found.path)))
      .orElse(cached.find(found => Files.exists(found.path)))
  }

  /** The pinned recording's corpus directory, fetched by `scripts/ci/pinned-corpus.sh` (cached in the identity cache) — the
   *  ADAPTER over that process, never a silent absence: a fetch that fails fails the test that asked, saying why. */
  def fetchPinned(country: Country): Path = {
    val run = new ProcessBuilder("scripts/ci/pinned-corpus.sh", "fetch", country.code).redirectError(ProcessBuilder.Redirect.INHERIT).start()
    val directory = new String(run.getInputStream.readAllBytes()).trim
    if run.waitFor() != 0 then throw new IllegalStateException(s"the pinned ${country.code} corpus could not be fetched (scripts/ci/pinned-corpus.sh fetch ${country.code}; its message is above)")
    Path.of(directory)
  }

  /** The corpus directories of the recordings in `cache`, newest run first (run ids grow with time). */
  private def cachedCorpora(cache: Path): Seq[Path] = {
    val recordings = cache.resolve("recordings")
    if !Files.isDirectory(recordings) then Nil
    else scala.util.Using.resource(Files.list(recordings))(_.iterator.asScala.toSeq)
      .filter(_.getFileName.toString.forall(_.isDigit)).sortBy(_.getFileName.toString.toLong)(using Ordering[Long].reverse)
      .map(_.resolve("pair/test/resources/fixtures/corpus"))
  }

  def recorded(country: Country, path: Path): ListingCorpus =
    new ListingCorpus(recordedLabel(country), country, { normalizer =>
      val slots = new CinemaSlotBuilder(country.language, new StringPool)
      CorpusFixture.readFrom(path).flatMap(row => row.films.map(row.cinema -> _)).map { case (cinema, cm) =>
        val clean = ScrapeListing.cleanTitle(cinema, cm.movie.title, normalizer)._1
        CorpusListing(cinema, cm.movie.rawTitle.getOrElse(cm.movie.title), slots.build(cm, clean, None), clean)
      }
    })

  /** Why a recorded corpus a spec wanted is not here — the cancel message, never a silent pass. */
  def absent(country: Country): String =
    s"corpus not present: no ${CorpusFixture.pathFor(country.code).getFileName} in KINOWO_IDENTITY_CORPUS_DIR, " +
      s"test/resources/fixtures/corpus (set $NewestRecordingFlag=1 to read the newest recording in the identity cache). The pinned recording's is fetched by default: " +
      s"scripts/ci/pinned-corpus.sh fetch ${country.code} (KINOWO_E2E_FETCH_PINNED is off here), or point KINOWO_IDENTITY_CORPUS_DIR at a directory holding the file."
}
