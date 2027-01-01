package clients.rialto

import clients.tools.{FakeHttpFetch, ScriptedByUrlHttpFetch}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.pl.RialtoClient

/** Each event page is read on a thread named for the batch, so a thread dump of a slow scrape says what it is reading. */
class RialtoThreadsSpec extends AnyFlatSpec with Matchers {

  "RialtoClient" should "read the event pages on threads named rialto-events" in {
    val recorded = new FakeHttpFetch("rialto")
    val threads  = new java.util.concurrent.ConcurrentHashMap[String, String]()
    new RialtoClient(new ScriptedByUrlHttpFetch(url => { threads.put(url, Thread.currentThread.getName); recorded.get(url) })).fetch()
    import scala.jdk.CollectionConverters.*
    val eventThreads = threads.asScala.collect { case (url, thread) if url.contains("/wydarzenie/") => thread }
    eventThreads should not be empty
    all(eventThreads) should startWith("rialto-events-fetch-")
  }
}
