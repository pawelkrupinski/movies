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
    val found = ListingCorpora.recordedPath(Country.UnitedStates, None, Some(cache), newestCached = true)
    found.map(_.path) shouldBe Some(newest)
    found.map(_.origin).get should (include("38713274617") and include(ListingCorpora.NewestRecordingFlag))
    // the default reads what the gate reads: a cached recording alone is no corpus
    ListingCorpora.recordedPath(Country.UnitedStates, None, Some(cache), newestCached = false) shouldBe None
    // a directory named for the run wins over the cache
    val named = tempDirectory("corpora")
    Files.write(named.resolve("cinema-scrapes-us.json.gz"), Array.emptyByteArray)
    ListingCorpora.recordedPath(Country.UnitedStates, Some(named), Some(cache), newestCached = true) shouldBe
      Some(ListingCorpora.RecordedFile(named.resolve("cinema-scrapes-us.json.gz"), "KINOWO_IDENTITY_CORPUS_DIR"))
    ListingCorpora.recordedPath(Country.UnitedStates, None, Some(tempDirectory("empty")), newestCached = true) shouldBe None
  }

  it should "prefer the checked-in corpus to a cached recording" in {
    val cache = tempDirectory("identity-cache")
    corpusIn(cache, "38713274617", "pl")
    ListingCorpora.recordedPath(Country.Poland, None, Some(cache), newestCached = true).map(_.origin).get should include("checked in")
  }
}
