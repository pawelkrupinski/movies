package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MemoizedHttpFetchSpec extends AnyFlatSpec with Matchers {

  /** Records every URL the decorator actually forwards, and answers per URL:
   *  a `404` prefix throws, anything else comes back as the body. */
  private def recordingFetch = new RequestLoggingHttpFetch(url =>
    if url.startsWith("404") then throw new HttpStatusException(404, "GET", url, None) else s"body of $url")

  "MemoizedHttpFetch" should "fetch a repeated URL once and replay the body" in {
    val underlying = recordingFetch
    val fetch = new MemoizedHttpFetch(underlying)

    fetch.get("a") shouldBe "body of a"
    fetch.get("a") shouldBe "body of a"
    fetch.get("a") shouldBe "body of a"

    underlying.requested shouldBe List("a")
  }

  it should "still fetch distinct URLs separately, in call order" in {
    val underlying = recordingFetch
    val fetch = new MemoizedHttpFetch(underlying)

    fetch.get("a"); fetch.get("b"); fetch.get("a"); fetch.get("c")

    underlying.requested shouldBe List("a", "b", "c")
  }

  // A 404 IS the answer to a slug probe, not a transient error: re-probing the
  // same slug inside one ladder cannot come back different, so the failure is
  // memoised alongside the successes. Without this the dedup would miss exactly
  // the case that costs the most — a ladder where every probe misses.
  it should "replay a thrown failure without re-fetching" in {
    val underlying = recordingFetch
    val fetch = new MemoizedHttpFetch(underlying)

    val first  = intercept[RuntimeException](fetch.get("404/movie/sting"))
    val second = intercept[RuntimeException](fetch.get("404/movie/sting"))

    first.getMessage shouldBe second.getMessage
    underlying.requested shouldBe List("404/movie/sting")
  }

  it should "forward getBytes to the delegate rather than re-encoding a memoised String" in {
    // Per the HttpFetch contract for delegating wrappers: inheriting the default
    // would round-trip wire bytes through a UTF-8 decode and mojibake a legacy
    // single-byte page.
    val underlying = recordingFetch
    new MemoizedHttpFetch(underlying).getBytes("a")
    underlying.requested shouldBe List("bytes:a")
  }

  it should "collapse concurrent gets of the same URL to one fetch" in {
    // Rows are refreshed in parallel; a single memo instance is per-attempt, but
    // nothing stops an attempt from fanning out, so the map must be safe.
    val underlying = recordingFetch
    val fetch = new MemoizedHttpFetch(underlying)

    val threads = (1 to 8).map(_ => DedicatedThreads.unstarted(() => { fetch.get("a"); () }))
    threads.foreach(_.start())
    threads.foreach(_.join())

    underlying.requested shouldBe List("a")
  }

  // The fetch runs OUTSIDE the map: "Aa" and "BB" share a hash, so one bin. A request of the first that itself asks for
  // the second (a stand-in for another URL hashing to a bin a slow request holds) must not run into that bin held.
  it should "not hold the map's bin while a request is in flight" in {
    var fetch: MemoizedHttpFetch = null
    val underlying = new RequestLoggingHttpFetch(url => if url == "Aa" then fetch.get("BB") else s"body of $url")
    fetch = new MemoizedHttpFetch(underlying)

    fetch.get("Aa") shouldBe "body of BB"
  }

  // An interrupt says nothing about the URL: it is no outcome to replay, and whoever asks next must not wait for it.
  it should "ask again for a URL whose first fetch was interrupted, instead of waiting for it for ever" in {
    val asked = new java.util.concurrent.atomic.AtomicInteger
    val fetch = new MemoizedHttpFetch(new RequestLoggingHttpFetch(url =>
      if asked.incrementAndGet() == 1 then throw new InterruptedException("stopped") else s"body of $url"))

    an[InterruptedException] should be thrownBy fetch.get("a")
    scala.concurrent.Await.result(DedicatedThreads.future(fetch.get("a")), SpecTimeouts.Io) shouldBe "body of a"
    asked.get shouldBe 2
  }
}
