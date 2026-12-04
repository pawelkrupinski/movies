package services.movies

import tools.ScratchDirectories
import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}

class ListingCorporaSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private def corpusIn(cache: Path, run: String, code: String): Path = {
    val dir = cache.resolve(s"recordings/$run/pair/test/resources/fixtures/corpus")
    Files.createDirectories(dir)
    Files.write(dir.resolve(s"cinema-scrapes-$code.json.gz"), Array.emptyByteArray)
  }

  "a country's recorded corpus" should "come from the newest cached recording only on opt-in, naming the run" in {
    val cache = tempDirectory("identity-cache")
    corpusIn(cache, "38498856157", "us")
    val newest = corpusIn(cache, "38713274617", "us")
    corpusIn(cache, "38713274617arsenal", "us")  // a hand-named copy, no run of its own
    val found = ListingCorpora.recordedPath(Country.UnitedStates, None, Some(cache), newestCached = true, restoredIn = tempDirectory("empty-restored"))
    found.map(_.path) shouldBe Some(newest)
    found.map(_.origin).get should (include("38713274617") and include(ListingCorpora.NewestRecordingFlag))
    // the default reads what the gate reads: a cached recording alone is no corpus
    ListingCorpora.recordedPath(Country.UnitedStates, None, Some(cache), newestCached = false, restoredIn = tempDirectory("empty-restored")) shouldBe None
    // a directory named for the run wins over the cache
    val named = tempDirectory("corpora")
    Files.write(named.resolve("cinema-scrapes-us.json.gz"), Array.emptyByteArray)
    ListingCorpora.recordedPath(Country.UnitedStates, Some(named), Some(cache), newestCached = true) shouldBe
      Some(ListingCorpora.RecordedFile(named.resolve("cinema-scrapes-us.json.gz"), "KINOWO_IDENTITY_CORPUS_DIR"))
    ListingCorpora.recordedPath(Country.UnitedStates, None, Some(tempDirectory("empty")), newestCached = true) shouldBe None
  }

  it should "prefer the corpus a leg restored to a cached recording" in {
    val cache = tempDirectory("identity-cache")
    corpusIn(cache, "38713274617", "pl")
    val restored = tempDirectory("restored")
    Files.write(restored.resolve("cinema-scrapes-pl.json.gz"), Array.emptyByteArray)
    ListingCorpora.recordedPath(Country.Poland, None, Some(cache), newestCached = true, restoredIn = restored).map(_.origin).get should include("restored in")
  }

  it should "come from the pinned recording when nothing named or restored holds it, and never fetch it when something does" in {
    val pinned = tempDirectory("pinned-corpus")
    Files.write(pinned.resolve("cinema-scrapes-us.json.gz"), Array.emptyByteArray)
    Files.write(pinned.resolve("cinema-scrapes-pl.json.gz"), Array.emptyByteArray)
    val found = ListingCorpora.recordedPath(Country.UnitedStates, None, None, newestCached = false, Some(pinned))
    found.map(_.path) shouldBe Some(pinned.resolve("cinema-scrapes-us.json.gz"))
    found.map(_.origin).get should include("pinned recording")
    // Poland's is restored, and a named directory wins: the pinned one is asked for in neither case
    val restored = tempDirectory("restored")
    Files.write(restored.resolve("cinema-scrapes-pl.json.gz"), Array.emptyByteArray)
    ListingCorpora.recordedPath(Country.Poland, None, None, newestCached = false, fail("fetched though restored"), restored).map(_.origin).get should include("restored in")
    val named = tempDirectory("corpora")
    Files.write(named.resolve("cinema-scrapes-us.json.gz"), Array.emptyByteArray)
    ListingCorpora.recordedPath(Country.UnitedStates, Some(named), None, newestCached = false, fail("fetched though named")).map(_.origin) shouldBe Some("KINOWO_IDENTITY_CORPUS_DIR")
    // no pinned corpus for the country: absent, never a silent pass
    ListingCorpora.recordedPath(Country.Spain, None, None, newestCached = false, Some(pinned)) shouldBe None
  }
}
