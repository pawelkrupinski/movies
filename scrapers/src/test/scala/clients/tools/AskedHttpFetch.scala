package clients.tools

import java.util.concurrent.ConcurrentLinkedQueue

/** A capture replay that remembers what it was asked, for a spec asserting how many requests a fetch makes: each GET as
 *  `getRecord` words it (its url by default), each POST as `postRecord` does (not recorded by default). */
final class AskedHttpFetch(fixtureDirectory: String,
                           getRecord: String => Option[String] = Some(_),
                           postRecord: (String, String, String) => Option[String] = (_, _, _) => None) extends FakeHttpFetch(fixtureDirectory) {
  val asked = new ConcurrentLinkedQueue[String]

  override def get(url: String): String = { getRecord(url).foreach(asked.add); super.get(url) }
  override def post(url: String, body: String, contentType: String): String = {
    postRecord(url, body, contentType).foreach(asked.add)
    super.post(url, body, contentType)
  }
}
