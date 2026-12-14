package services.identity

import scala.collection.concurrent.TrieMap

import models.ListingKey
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, Dependency}

/** `inner`'s lookups, each read reported to `onRead` as a [[ReadEvent]] as it is answered; every other question
 *  forwarded as asked. */
private[identity] final class RecordingLookups(inner: IdentityLookups, onRead: ReadEvent => Unit) extends InterceptedLookups(inner) {
  override def hasDetail(listing: Listing): Boolean = { val has = inner.hasDetail(listing); onRead(ReadEvent.DetailPresence(listing, has)); has }
  protected def around[A](read: LookupRead[A], ask: => Answer[A]): Answer[A] = {
    val answer = ask
    onRead(read match {
      case LookupRead.Page(listing) => ReadEvent.DetailAnswered(listing, answer)
      case other                    => ReadEvent.LookupAnswered(other.dependency, answer)
    })
    answer
  }
}

/** The lookups a family's resolve read, as the family index records them: each read's [[Dependency]] with the answer
 *  and, as a receipt digests it ([[Dependency.digest]]), its digest; and which listings' venues publish a detail page.
 *  [[record]] is what a [[RecordingLookups]] reports to. Safe on any thread. */
private[identity] final class LookupLedger {
  val answers: TrieMap[Dependency, Answer[?]] = TrieMap.empty
  val detailed: TrieMap[ListingKey, Boolean] = TrieMap.empty
  def record(event: ReadEvent): Unit = event match {
    case ReadEvent.DetailAnswered(listing, answer) => answers.update(FamilyIndex.Lookups.detail(listing.key), answer)
    case ReadEvent.DetailPresence(listing, has)    => detailed.update(listing.key, has)
    case ReadEvent.LookupAnswered(dependency, answer) => answers.update(dependency, answer)
    case _: ReadEvent.FamilyAnswered                => ()
  }
  def reads: Map[Dependency, Long] = answers.toMap.map { case (dependency, answer) => dependency -> Dependency.digest(answer) }
}
