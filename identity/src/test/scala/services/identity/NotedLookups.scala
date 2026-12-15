package services.identity

import scala.collection.mutable

import services.identity.vocabulary.Answer

/** `inner`, every page, search and record asked of it noted in order: what a spec counting a resolve's asks reads. A page
 *  is noted by its venue and page, not the listing that asked it: a round asks each page once, through whichever listing
 *  comes first. */
final class NotedLookups(inner: IdentityLookups) extends InterceptedLookups(inner) {
  val asked: mutable.ArrayBuffer[String] = mutable.ArrayBuffer.empty
  protected def around[A](read: LookupRead[A], ask: => Answer[A]): Answer[A] = {
    read match {
      case LookupRead.Page(listing) => asked += s"page ${listing.venue} ${listing.page}"
      case LookupRead.Search(query) => asked += s"search ${query.sortKey}"
      case LookupRead.Record(film)  => asked += s"record $film"
      case _                        => ()
    }
    ask
  }
  /** Each ask noted, with how many times it was asked. */
  def multiset: Map[String, Int] = asked.groupMapReduce(identity)(_ => 1)(_ + _)
}
