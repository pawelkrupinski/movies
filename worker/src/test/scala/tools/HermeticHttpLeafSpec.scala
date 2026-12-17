package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Paths}
import tools.ThePoint.thePoint
import tools.SpecCleanup.afterwards

/**
 * The wire a hermetic convergence leg runs on: it refuses every request and names the
 * fixture the recorder would have written for it, so a gap in a recording is a precise
 * failure ("record this file") rather than a live fill that quietly makes the verdict
 * depend on whether Cinemeta was up.
 */
class HermeticHttpLeafSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  "the hermetic leaf" should "refuse every verb and remember each request once" in {
    val missing = new MissingFixtures
    val leaf    = new HermeticHttpLeaf(missing)

    thePoint {
      a [MissingFixtureException] should be thrownBy leaf.get("https://api.test/a?q=1")
      a [MissingFixtureException] should be thrownBy leaf.get("https://api.test/a?q=1", Map("Authorization" -> "x"))
      a [MissingFixtureException] should be thrownBy leaf.getBytes("https://api.test/b")
      a [MissingFixtureException] should be thrownBy leaf.post("https://api.test/graphql", """{"id":1}""", "application/json")

      missing.size shouldBe 3
    }
  }

  // The key is only useful if it is the file the RECORDER writes — otherwise the report
  // sends whoever reads it looking for a name no recording will ever produce.
  it should "name the exact file a recording of the same request writes" in {
    val tree = s"hermetic-leaf-spec-${java.util.UUID.randomUUID()}"
    val root = Paths.get(settings.FixtureRoot.RepositoryRelative.of(tree))
    afterwards(if (Files.exists(root)) Files.walk(root).sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p))) {
      val answering = new clients.tools.ScriptedByMethodHttpFetch(_ => "body", (_, _) => "posted")
      val recorder = new clients.tools.RecordingHttpFetch(tree, answering, foldYear = false)
      val get  = "https://api.themoviedb.org/3/search/movie?query=Dune&year=2021&api_key=k"
      val post = "https://caching.graphql.imdb.com/"
      recorder.get(get)
      recorder.post(post, """{"id":"tt1"}""", "application/json")

      val missing = new MissingFixtures
      val leaf    = new HermeticHttpLeaf(missing)
      an [Exception] should be thrownBy leaf.get(get)
      an [Exception] should be thrownBy leaf.post(post, """{"id":"tt1"}""", "application/json")

      thePoint {
        missing.keys.map(_._1).foreach { key =>
          withClue(s"$key: ")(Files.isRegularFile(root.resolve(key)) shouldBe true)
        }
      }
    }
  }

  // What the next leg's convergence row fetches before its suite: every GET and BYTES gap, with the verb the remembered
  // verdicts key it by and any credential in its URL masked — the fill signs those again with the key it holds
  // (`FillCredentials`) — and every POST whose URL and body name no credential, whole. Never a credential, and never a
  // request whose credential is only in a header or its body: a public release asset names these.
  "the refetch list" should "carry every request the fill can ask as it was asked, credentials masked, and nothing else" in {
    val missing = new MissingFixtures
    val leaf    = new HermeticHttpLeaf(missing)
    an [Exception] should be thrownBy leaf.get("https://www.flicks.us/movie/toy-story-5/")
    an [Exception] should be thrownBy leaf.getBytes("https://drafthouse.com/s/mother/v2/schedule/presentation/akira")
    an [Exception] should be thrownBy leaf.get("https://www.omdbapi.com/?t=A&apikey=secret")
    an [Exception] should be thrownBy leaf.get("https://api.themoviedb.org/3/movie/1018?language=pl-PL&api_key=secret",
      Map("Authorization" -> "Bearer secret"))
    an [Exception] should be thrownBy leaf.get("https://api.test/bearer", Map("Authorization" -> "Bearer secret"))
    an [Exception] should be thrownBy leaf.post("https://caching.graphql.imdb.com/", """{"id":"tt1"}""", "application/json")
    an [Exception] should be thrownBy leaf.post("https://api.test/token", "grant_type=client_credentials&client_secret=secret",
      "application/x-www-form-urlencoded")

    val file = tempDirectory("refetch").resolve("enrichment-us.refetch.tsv")
    missing.writeRefetches(file) shouldBe 5
    val lines = java.nio.file.Files.readAllLines(file).toArray(Array.empty[String]).toSeq
    thePoint {
      lines.flatMap(MissingFixtures.Refetch.parse).map(_._2) shouldBe Seq(
        MissingFixtures.Refetch("GET", "https://api.themoviedb.org/3/movie/1018?language=pl-PL&api_key=***"),
        MissingFixtures.Refetch("POST", "https://caching.graphql.imdb.com/",
          Some(MissingFixtures.Refetch.Body("application/json", """{"id":"tt1"}"""))),
        MissingFixtures.Refetch("BYTES", "https://drafthouse.com/s/mother/v2/schedule/presentation/akira"),
        MissingFixtures.Refetch("GET", "https://www.flicks.us/movie/toy-story-5/"),
        MissingFixtures.Refetch("GET", "https://www.omdbapi.com/?t=A&apikey=***"))
      lines.mkString should not include "secret"
      lines.head shouldBe "# 5 fetchable gap(s)"
      withClue("a release refuses a zero-byte asset: ") {
        val none = file.resolveSibling("enrichment-de.refetch.tsv")
        new MissingFixtures().writeRefetches(none) shouldBe 0
        java.nio.file.Files.size(none) should be > 0L
      }
      missing.size shouldBe 7
      missing.report("enrichment-us") should include("by host: ")
    }
  }

  /** The requests `missing` writes down for a fill to make, `expected` of them. */
  private def listedRefetches(missing: MissingFixtures, expected: Int): Seq[MissingFixtures.Refetch] = {
    val file = tempDirectory("refetch").resolve("enrichment.refetch.tsv")
    missing.writeRefetches(file) shouldBe expected
    Files.readAllLines(file).toArray(Array.empty[String]).toSeq.flatMap(MissingFixtures.Refetch.parse).map(_._2)
  }

  // RedactedUrl masks more names than a fixture's key ignores: `key=` (Firestore's) is hashed into the key, so the masked
  // URL names a fixture no real request writes — the fill could neither find it held nor sign it, and asked it never.
  it should "list no request whose masked credential the fixture key hashes" in {
    val missing = new MissingFixtures
    val leaf    = new HermeticHttpLeaf(missing)
    thePoint {
      an [Exception] should be thrownBy leaf.get("https://firestore.test/v1/documents/films?key=secret")
      an [Exception] should be thrownBy leaf.getBytes("https://cdn.test/poster.jpg?sig=secret")
      an [Exception] should be thrownBy leaf.get("https://api.themoviedb.org/3/movie/1?api_key=secret")

      listedRefetches(missing, expected = 1) shouldBe Seq(MissingFixtures.Refetch("GET", "https://api.themoviedb.org/3/movie/1?api_key=***"))
      missing.size shouldBe 3
    }
  }

  // Wikidata's client sends only a User-Agent, which Wikimedia requires and the fill sends again itself: its searches are
  // listed as bare GETs. Before, every one went unlisted — DE's six over recording 3166 (verify run 3240) wrote "0
  // fetchable gap(s)", and no fill could close them. Another header beside it is still a header GET, never listed.
  it should "list a Wikidata search asked with its own User-Agent, and no other header GET" in {
    val missing = new MissingFixtures
    val leaf    = new HermeticHttpLeaf(missing)
    val search  = "https://www.wikidata.org/w/api.php?action=wbsearchentities&search=Broder&language=de&format=json"
    thePoint {
      an [Exception] should be thrownBy leaf.get(search, settings.WikidataUserAgent.Default.header)
      an [Exception] should be thrownBy leaf.get(s"$search&x=1", settings.WikidataUserAgent.Default.header + ("Authorization" -> "Bearer x"))
      an [Exception] should be thrownBy leaf.get("https://api.test/ua", settings.WikidataUserAgent.Default.header)

      listedRefetches(missing, expected = 1) shouldBe Seq(MissingFixtures.Refetch("GET", search))
    }
  }

  // A remembered failure is keyed without the headers it was sent with, so the cache reports a header GET as "GET": the
  // fill would send it bare and record the bare answer at the same key. The leaf's rule applies to it too.
  "a remembered failure" should "be listed by the leaf's rule, headers included" in {
    val missing = new MissingFixtures
    val list    = MissingFixtures.listingPassingFailures(missing)
    val failed  = CachedResponse.Failed(Some(503), "GET", "HTTP 503")
    list(CachingEnrichmentFetch.Replayed("GET", "https://api.test/bearer", None, failed, withHeaders = true))
    list(CachingEnrichmentFetch.Replayed("GET", "https://api.themoviedb.org/3/movie/2?api_key=secret", None, failed, withHeaders = true))
    list(CachingEnrichmentFetch.Replayed("GET", "https://firestore.test/doc?key=secret", None, failed))
    list(CachingEnrichmentFetch.Replayed("GET", "https://www.flicks.us/movie/a/", None, failed))

    val file = tempDirectory("refetch").resolve("enrichment-us.refetch.tsv")
    thePoint {
      missing.writeRefetches(file) shouldBe 2
      Files.readAllLines(file).toArray(Array.empty[String]).toSeq.flatMap(MissingFixtures.Refetch.parse).map(_._2) shouldBe Seq(
        MissingFixtures.Refetch("GET", "https://api.themoviedb.org/3/movie/2?api_key=***"),
        MissingFixtures.Refetch("GET", "https://www.flicks.us/movie/a/"))
    }
  }

  "the cache" should "say a replayed failure was asked with headers" in {
    val cache = new EnrichmentCache(new InMemoryEnrichmentCacheStore(), _root_.tools.SpecStopwatch.Frozen, transients = EnrichmentCache.Transients.Replayed)
    cache.remember(CachingEnrichmentFetch.keyOf("GET", "https://api.test/h"), CachedResponse.Failed(Some(503), "GET", "HTTP 503"))
    val seen  = new java.util.concurrent.ConcurrentLinkedQueue[CachingEnrichmentFetch.Replayed]()
    val fetch = new CachingEnrichmentFetch(cache, new clients.tools.FailingHttpFetch(), r => { seen.add(r); () })
    thePoint {
      an [Exception] should be thrownBy fetch.get("https://api.test/h", Map("Authorization" -> "Bearer x"))
      an [Exception] should be thrownBy fetch.get("https://api.test/h")
      seen.toArray(Array.empty[CachingEnrichmentFetch.Replayed]).map(_.withHeaders).toSeq shouldBe Seq(true, false)
    }
  }

  "the refetch list" should "be written under target/, never in the source tree" in {
    thePoint {
      MissingFixtures.refetchListOf(Paths.get("test/resources/fixtures/enrichment-us")) shouldBe
        Paths.get("target/enrichment-us.refetch.tsv")
    }
  }

  "the missing-fixture report" should "count every gap, list them in a stable order, and never print a credential" in {
    val missing = new MissingFixtures
    val leaf    = new HermeticHttpLeaf(missing)
    Seq("https://www.omdbapi.com/?t=B&apikey=secret", "https://a.test/x", "https://www.omdbapi.com/?t=A&apikey=secret")
      .foreach(url => an [Exception] should be thrownBy leaf.get(url))

    val report = missing.report("enrichment-pl", limit = 2)
    thePoint {
      report should include("needed 3 request(s)")
      report should include("… and 1 more")
      report should not include "secret"
      report should include("Record scrape fixtures")
      missing.keys.map(_._1) shouldBe missing.keys.map(_._1).sorted
    }
  }
}
