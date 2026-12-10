package clients.tools

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

import tools.GetOnlyHttpFetch

/** Answers each url's GETs from a queue of its own, in order -- a body to return or a failure to throw --, for a spec about how a
 *  client recovers: the first ask fails, the next one succeeds. An ask past its queue, or of any other url, fails the test. */
class QueuedAnswersHttpFetch(answers: (String, Seq[Either[Throwable, String]])*) extends GetOnlyHttpFetch {
  private val queues = answers.map { case (url, queued) => url -> new ConcurrentLinkedQueue(queued.asJava) }.toMap
  private val asked  = new ConcurrentLinkedQueue[String]

  /** Every url asked, in order. */
  def calls: List[String] = asked.asScala.toList

  override def get(url: String): String = {
    asked.add(url)
    queues.get(url).flatMap(queue => Option(queue.poll())).getOrElse(throw new RuntimeException(s"unexpected url=$url")).fold(throw _, identity)
  }
}
