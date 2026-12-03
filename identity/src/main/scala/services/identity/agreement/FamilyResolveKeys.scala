package services.identity.agreement

import services.identity.IdentityLookups
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, DetailFacts, VoterFamily}

/** What a family's own resolve reads ([[FamilyIdentification]]), each a key it is decided over in rounds
 *  ([[HeldAnswers]]): the family's answers ([[FamilyKeys.FamilyKey]]) and the venues' pages beside them ([[PageKey]]). */
object FamilyResolveKeys {
  /** Where a family's resolve reads from: the family's `answers`, and the `venues`' pages. */
  final class Source(val answers: FamilyAnswers, val venues: IdentityLookups)
  object Source { def apply(answers: FamilyAnswers, venues: IdentityLookups): Source = new Source(answers, venues) }

  /** A question a family's resolve reads, read of its [[Source]]. */
  trait ResolveKey[A] extends HeldAnswers.Key[A] { def readFrom(source: Source): A }

  /** A venue's page a family's resolve reads, as the venues' lookups answer it. */
  sealed trait PageKey[A] extends ResolveKey[A] {
    def readFrom(venues: IdentityLookups): A
    final def readFrom(source: Source): A = readFrom(source.venues)
  }
  /** Does `listing`'s venue publish a detail page? */
  final case class HasPage(listing: Listing) extends PageKey[Boolean] {
    def readFrom(venues: IdentityLookups): Boolean = venues.hasDetail(listing)
  }
  /** What `listing`'s venue's detail page states. */
  final case class Page(listing: Listing) extends PageKey[Answer[Option[DetailFacts]]] {
    def readFrom(venues: IdentityLookups): Answer[Option[DetailFacts]] = venues.detail(listing)
  }

  /** What `family`'s resolve holds (`held`): its answers and the venues' pages, by key. */
  final class Held(val family: VoterFamily, held: HeldAnswers) {
    def apply[A](key: ResolveKey[A]): A                     = held(key)
    def record(id: String): Answer[Option[SourceRecord]]    = held(FamilyKeys.Record(family, id))
    def hasPage(listing: Listing): Boolean                  = held(HasPage(listing))
    def page(listing: Listing): Answer[Option[DetailFacts]] = held(Page(listing))
    /** Each of `keys` held, those not held yet read in one round ([[HeldAnswers.hold]]). */
    def hold(keys: Iterable[ResolveKey[?]]): Unit           = held.hold(keys)
  }

  /** What `decide` -- a family's resolve -- comes to over what it reads of `source`, each read of it once, with the
   *  answers it ended holding: exactly what it read ([[HeldAnswers.rounds]]). */
  def resolved[R](source: Source)(decide: Held => R): (R, Map[HeldAnswers.Key[?], Any]) =
    HeldAnswers.rounds[ResolveKey[?], R](_.map(_.readFrom(source)))(held => decide(new Held(source.answers.family, held)))
}
