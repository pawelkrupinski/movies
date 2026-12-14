package tools

import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** `underlying`, every request that passes through it written down as it ends — its method (`GET`, `BYTES` or `POST`),
 *  URL, POST body, and the failure it ended in, if any — so the caller can say WHICH requests were made, how many, in
 *  what order, and which failed. A sweep counts what its minute's allowance was spent on, a coverage measure files each
 *  request under the lookup that made it, and a spec asserts what a client asked for.
 *
 *  Safe across threads: clients fan requests across a pool. An entry is written when its request ENDS, so requests
 *  made side by side are in the order they finished. */
final class RequestJournal(underlying: HttpFetch) extends ForwardingHttpFetch {
  import RequestJournal.Entry

  private val written = new ConcurrentLinkedQueue[Entry]()

  /** Every request so far, in the order they ended. A snapshot: read it after the work under test has finished. */
  def entries: Seq[Entry] = written.asScala.toSeq

  /** How many requests have been made so far. */
  def size: Int = written.size

  /** The URLs of every GET (string or bytes), in order. */
  def gets: Seq[String] = entries.collect { case e if e.method != RequestJournal.Post => e.url }

  /** The URLs of every POST, in order. */
  def posts: Seq[String] = entries.collect { case e if e.method == RequestJournal.Post => e.url }

  /** The bodies of every POST, in order. */
  def postBodies: Seq[String] = entries.flatMap(_.body)

  /** Takes the entries written so far out of the journal, in order: what a caller files under the work that just ended. */
  def drain(): Seq[Entry] = Iterator.continually(Option(written.poll())).takeWhile(_.nonEmpty).flatten.toList

  protected def next(url: String): HttpFetch = underlying
  protected def around[T](url: String)(call: HttpFetch => T): T = noted(RequestJournal.Get, url, None)(call(underlying))

  override def getBytes(url: String): Array[Byte] = noted(RequestJournal.Bytes, url, None)(underlying.getBytes(url))
  override def post(url: String, body: String, contentType: String): String =
    noted(RequestJournal.Post, url, Some(body))(underlying.post(url, body, contentType))
  override def post(url: String, body: String, contentType: String, headers: Map[String, String]): String =
    noted(RequestJournal.Post, url, Some(body))(underlying.post(url, body, contentType, headers))
  override def postReply(url: String, body: String, contentType: String): HttpReply =
    noted(RequestJournal.Post, url, Some(body))(underlying.postReply(url, body, contentType))

  private def noted[T](method: String, url: String, body: Option[String])(call: => T): T =
    try {
      val answer = call
      written.add(Entry(method, url, body, None))
      answer
    } catch {
      case NonFatal(e) =>
        written.add(Entry(method, url, body, Some(e)))
        throw e
    }
}

object RequestJournal {
  val Get   = "GET"
  val Bytes = "BYTES"
  val Post  = "POST"

  /** One request: its method, URL, POST body, and the failure it ended in (`None`: it was answered). */
  final case class Entry(method: String, url: String, body: Option[String], failure: Option[Throwable])
}
