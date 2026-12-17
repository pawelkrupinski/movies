package tools

import clients.tools.HeadersByUrlHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicLong
import scala.concurrent.duration._
import scala.jdk.CollectionConverters._
import tools.ThePoint.thePoint

/**
 * The fetching half of "every convergence build publishes the missing data it found": what a hermetic
 * leg's tree could not answer, fetched by the next leg's convergence row before its suite, within a budget, into a
 * tree that suite and the legs after it replay.
 */
class MissingFixtureFillSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private val Tree = "enrichment-us"
  private def gap(url: String) = MissingFixtures.Refetch("GET", url)

  private class Live(answer: String => String = url => s"page $url",
                           val asked: ConcurrentLinkedQueue[String] = new ConcurrentLinkedQueue[String](),
                           val headers: ConcurrentLinkedQueue[Map[String, String]] = new ConcurrentLinkedQueue[Map[String, String]]())
      extends HeadersByUrlHttpFetch((url, sent) => { if (sent.nonEmpty) headers.add(sent); asked.add(url); answer(url) })

  private def withRoots(test: (settings.FixtureRoot, settings.FixtureRoot) => Unit): Unit = {
    val held = tempDirectory("fill-held")
    val out  = tempDirectory("fill-out")
    try test(settings.FixtureRoot(held), settings.FixtureRoot(out))
    finally Seq(held, out).foreach(root => Files.walk(root).sorted(java.util.Comparator.reverseOrder()).forEach(p => Files.deleteIfExists(p)))
  }

  "a fill" should "write each page it fetches where a hermetic replay of the tree looks for it" in withRoots { (held, out) =>
    val live = new Live
    val page = "https://www.flicks.us/movie/toy-story-5/"
    val outcome = new MissingFixtureFill(MissingFixtureFill.heldIn(held, Tree), MissingFixtureFill.recordingInto(out, Tree, live), threads = 2)
      .fill(Seq(gap(page)), 1.minute)

    outcome.fetched shouldBe 1
    new clients.tools.FakeHttpFetch(Tree, strict = true, foldYear = false, root = out).get(page) shouldBe s"page $page"
    MissingFixtureFill.heldIn(out, Tree)(gap(page)) shouldBe true
  }

  // A page gone from the origin is a verdict the hermetic replay should give, as the recording would have:
  // remembered. A 503 says nothing about the page: the next leg's fill asks again.
  it should "remember a durable verdict, and only a durable one" in withRoots { (held, out) =>
    val gone  = "https://drafthouse.com/s/mother/v2/schedule/presentation/gone"
    val flaky = "https://drafthouse.com/s/mother/v2/schedule/presentation/flaky"
    val live  = new Live(url => throw new HttpStatusException(if (url == gone) 404 else 503, "GET", url, None))
    val outcome = new MissingFixtureFill(MissingFixtureFill.heldIn(held, Tree), MissingFixtureFill.recordingInto(out, Tree, live), threads = 1)
      .fill(Seq(gap(gone), gap(flaky)), 1.minute)

    outcome.failed shouldBe 2
    MissingFixtureFill.heldIn(out, Tree)(gap(gone)) shouldBe true
    MissingFixtureFill.heldIn(out, Tree)(gap(flaky)) shouldBe false
    withClue("what the next fills skip for a while, so a refusing origin is not re-asked every run: ") {
      outcome.refused shouldBe Seq(gap(flaky))
    }
  }

  // The list the next fills skip (convergence-fill.sh `gaps`): the refused gaps under their own fixture keys, in the
  // refetch list's own format.
  it should "write the gaps it was refused as a list of its own" in {
    val file = tempDirectory("refused").resolve("refused.tsv")
    val flaky = MissingFixtures.Refetch("GET", "https://www.flicks.us/movie/flaky/")
    MissingFixtureFill.writeRefused(file, Seq("k-flaky" -> flaky, "k-other" -> gap("https://www.flicks.us/movie/other/")), Seq(flaky))
    thePoint {
      Files.readAllLines(file).asScala.toSeq shouldBe Seq("# 1 refused gap(s)", MissingFixtures.Refetch.line("k-flaky", flaky))
    }
  }

  it should "never ask again what an earlier fill already holds" in withRoots { (held, out) =>
    val page = "https://www.flicks.us/movie/akira-1988/"
    MissingFixtureFill.recordingInto(held, Tree, new Live).get(page)
    val live = new Live
    val outcome = new MissingFixtureFill(MissingFixtureFill.heldIn(held, Tree), MissingFixtureFill.recordingInto(out, Tree, live), threads = 1)
      .fill(Seq(gap(page)), 1.minute)

    outcome.alreadyHeld shouldBe 1
    live.asked.asScala shouldBe empty
  }

  // The budget is what keeps a row's pre-suite fill inside its ~90 s: a request not started by then is the next leg's.
  it should "start nothing past its budget, and say how many it left" in {
    val now  = new AtomicLong(0L)
    val live = new Live(url => { now.addAndGet(40.seconds.toNanos); s"page $url" })
    val outcome = new MissingFixtureFill(_ => false, live, threads = 1, nanoTime = () => now.get)
      .fill((1 to 5).map(i => gap(s"https://www.flicks.us/movie/film-$i/")), 1.minute)

    thePoint {
      outcome.fetched shouldBe 2
      outcome.unreached shouldBe 3
      outcome.describe should include("3 left for the next leg")
    }
  }

  // Flicks is paced at 200 ms a request; listed first, it would hold every other host's pages behind it.
  "a fill's order" should "take the hosts in turn" in {
    val order = MissingFixtureFill.interleavedByHost(Seq(
      gap("https://www.flicks.us/movie/a/"), gap("https://www.flicks.us/movie/b/"), gap("https://www.flicks.us/movie/c/"),
      gap("https://drafthouse.com/x"), gap("https://drafthouse.com/y")))
    thePoint {
      order.map(g => Path.of(java.net.URI.create(g.url).getPath).getFileName.toString) shouldBe Seq("x", "a", "y", "b", "c")
    }
  }

  // A TMDB gap is listed with its key masked: the fill signs it again with the key it holds, as the TMDB client does —
  // query parameter and bearer header — and records the answer where a replay looks for it, which no key reaches. A
  // gap whose credential it does not hold is left for the recorder, never asked with the mask in it.
  it should "sign a masked request with the credential it holds, and leave one it holds none for" in withRoots { (held, out) =>
    val live   = new Live(url => s"""{"id":1018,"asked":"${url.length}"}""")
    val tmdb   = "https://api.themoviedb.org/3/movie/1018?language=pl-PL&api_key=***"
    val omdb   = "https://www.omdbapi.com/?t=A&apikey=***"
    val signer = FillCredentials(Some(settings.TmdbApiKey("k3y")))
    val outcome = new MissingFixtureFill(MissingFixtureFill.heldIn(held, Tree), MissingFixtureFill.recordingInto(out, Tree, live),
        threads = 1, sign = signer.sign).fill(Seq(gap(tmdb), gap(omdb)), 1.minute)

    live.asked.asScala.toSeq shouldBe Seq("https://api.themoviedb.org/3/movie/1018?language=pl-PL&api_key=k3y")
    live.headers.asScala.toSeq shouldBe Seq(settings.TmdbApiKey("k3y").authorization)
    (outcome.fetched, outcome.unsigned) shouldBe (1, 1)
    MissingFixtureFill.heldIn(out, Tree)(gap(tmdb)) shouldBe true
    Files.walk(out.value).iterator().asScala.filter(Files.isRegularFile(_)).map(Files.readString).mkString should not include "k3y"
  }

  // Wikimedia refuses a request without a meaningful User-Agent: a Wikidata gap is asked with its client's own, as the
  // pipeline asked it (`MissingFixtures.ResentHeaders`); any other host's bare GET goes out with no header added.
  it should "ask a Wikidata gap with Wikidata's User-Agent, and a bare gap with none" in withRoots { (held, out) =>
    val live    = new Live(_ => """{"search":[]}""")
    val search  = "https://www.wikidata.org/w/api.php?action=wbsearchentities&search=Broder&language=de&format=json"
    val outcome = new MissingFixtureFill(MissingFixtureFill.heldIn(held, Tree), MissingFixtureFill.recordingInto(out, Tree, live),
        threads = 1, sign = FillCredentials(None).sign).fill(Seq(gap(search), gap("https://www.flicks.us/movie/a/")), 1.minute)

    outcome.fetched shouldBe 2
    live.headers.asScala.toSeq shouldBe Seq(settings.WikidataUserAgent.Default.header)
    MissingFixtureFill.heldIn(out, Tree)(gap(search)) shouldBe true
  }

  // IMDb's GraphQL is a POST of a query naming a title: the fill asks it again, body and all, and records the answer
  // where a replay of the same POST looks for it.
  it should "ask a POST gap again with its body, and record it where a replay of it looks" in withRoots { (held, out) =>
    val posted = new ConcurrentLinkedQueue[(String, String, String)]()
    val live  = new Live {
      override def post(url: String, body: String, contentType: String): String = { posted.add((url, body, contentType)); s"""{"data":{"title":{"id":"tt1"}}}""" }
    }
    val body = """{"query":"{ title(id: \"tt1\") { id } }"}"""
    val gap  = MissingFixtures.Refetch("POST", "https://caching.graphql.imdb.com/", Some(MissingFixtures.Refetch.Body("application/json", body)))
    new MissingFixtureFill(MissingFixtureFill.heldIn(held, Tree), MissingFixtureFill.recordingInto(out, Tree, live), threads = 1)
      .fill(Seq(gap), 1.minute).fetched shouldBe 1

    posted.asScala.toSeq shouldBe Seq(("https://caching.graphql.imdb.com/", body, "application/json"))
    new clients.tools.FakeHttpFetch(Tree, strict = true, foldYear = false, root = out)
      .post("https://caching.graphql.imdb.com/", body, "application/json") should include ("tt1")
    MissingFixtureFill.heldIn(out, Tree)(gap) shouldBe true
  }

  // A leg's fill checks what is held against the leg's own tree, whose remembered verdicts include the passing failure
  // that made the request a gap: a circuit the recording opened on itself. Taken for an answer, it was "already held"
  // on every run and never fetched — Poland's Wikidata lookups (run 37666942870). Only an answer holds a request.
  it should "hold a request a 404 is remembered for, and not one only a passing failure is remembered for" in withRoots { (held, _) =>
    val passing = gap("https://www.wikidata.org/w/api.php?action=query&srsearch=passing&format=json")
    val gone    = gap("https://www.wikidata.org/w/api.php?action=query&srsearch=gone&format=json")
    val store   = new FileEnrichmentCacheStore(FileEnrichmentCacheStore.beside(held, Tree), FileEnrichmentCacheStore.NeverExpires)
    store.put(CachingEnrichmentFetch.keyOf("GET", passing.url), CachedResponse.Failed(None, "GET", "tools.CircuitOpenException: circuit open"))
    store.put(CachingEnrichmentFetch.keyOf("GET", gone.url), CachedResponse.Failed(Some(404), "GET", "HTTP 404"))
    MissingFixtureFill.heldIn(held, Tree)(passing) shouldBe false
    MissingFixtureFill.heldIn(held, Tree)(gone) shouldBe true
  }

  // Cineworld answers CI's own address 403 and production reaches it through the residential proxy: the fill asks every
  // gap directly, and only one the origin refused goes again through the proxy. An answer — a 404 included — is final.
  "a fill's route" should "go through the proxy only for what the origin refused directly, and never without one" in {
    val refused = "https://www.cineworld.co.uk/api/gatsby-source-boxofficeapi/movies?id=1"
    val gone    = "https://www.cineworld.co.uk/api/gatsby-source-boxofficeapi/movies?id=2"
    val direct  = new Live(url => throw new HttpStatusException(if (url == refused) 403 else 404, "GET", url, None))
    val proxy   = new Live(url => s"proxied $url")
    val route   = MissingFixtureFill.route(direct, Some(proxy))
    thePoint {
      route.get(refused) shouldBe s"proxied $refused"
      an [HttpStatusException] should be thrownBy route.get(gone)
      proxy.asked.asScala.toSeq shouldBe Seq(refused)
      MissingFixtureFill.route(direct, None) should be theSameInstanceAs direct
    }
  }

  // The list is read from a file another job wrote: a body holding tabs and newlines survives the round trip.
  "a refetch line" should "carry a POST's body whole through the list" in {
    val gap = MissingFixtures.Refetch("POST", "https://caching.graphql.imdb.com/",
      Some(MissingFixtures.Refetch.Body("application/json", "{\n\t\"query\": \"x\"\n}")))
    thePoint {
      MissingFixtures.Refetch.parse(MissingFixtures.Refetch.line("key", gap)) shouldBe Some("key" -> gap)
    }
  }
}
