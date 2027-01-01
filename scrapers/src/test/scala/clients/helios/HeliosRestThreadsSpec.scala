package clients.helios

import clients.tools.{FakeHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.HeliosClient
import services.movies.SingleCountryNormalizer.titleNormalizer

/** The REST feed's three batches of reads (the regular films' bodies, the event films' bodies, the screens' names) each run
 *  on threads named for their batch, so a thread dump or a hung-scrape diagnosis says which batch a read belongs to. */
class HeliosRestThreadsSpec extends AnyFlatSpec with Matchers {

  "HeliosClient" should "read the movie bodies, the event films' bodies and the screens' names on threads named for each batch" in {
    val threads = new java.util.concurrent.ConcurrentHashMap[String, String]()
    Seq("rest-enrichment", "event-room", "event-radomiak").foreach { fixture =>
      val recorded = new FakeHttpFetch(s"helios/$fixture")
      new HeliosClient(new ScriptedByUrlHttpFetch(url => { threads.put(s"$fixture $url", Thread.currentThread.getName); recorded.get(url) }),
        titles = titleNormalizer, today = _root_.tools.SpecClock.PinnedDay).fetch()
    }
    import scala.jdk.CollectionConverters.*
    val batches = threads.asScala.collect { case (url, thread) if url.contains("/api/") => thread.replaceFirst("-fetch-\\d+$", "") }.toSet
    batches should contain allOf ("helios-movies", "helios-event-films", "helios-screens")
  }
}
