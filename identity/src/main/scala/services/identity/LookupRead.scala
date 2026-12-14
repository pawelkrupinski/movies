package services.identity

import models.TmdbId
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{CandidateQuery, Dependency, DetailFacts, Hit, ProseWords}

/** One ask of an [[IdentityLookups]]' answer methods, typed by the answer it gets: what an [[InterceptedLookups]] sees. */
enum LookupRead[A] {
  case Page(listing: Listing)        extends LookupRead[Option[DetailFacts]]
  case Search(query: CandidateQuery) extends LookupRead[Seq[Hit]]
  case Record(film: TmdbId)          extends LookupRead[Option[Film]]
  case Release(film: TmdbId)         extends LookupRead[Option[java.time.LocalDate]]
  case Cast(film: TmdbId)            extends LookupRead[Option[Seq[String]]]
  case Overview(film: TmdbId)        extends LookupRead[Option[ProseWords]]

  /** The read as the family index and a receipt name it ([[FamilyIndex.Lookups]]). */
  def dependency: Dependency = this match {
    case Page(listing)  => FamilyIndex.Lookups.detail(listing.key)
    case Search(query)  => FamilyIndex.Lookups.search(query)
    case Record(film)   => FamilyIndex.Lookups.record(film, Dependency.Aspect.Answer)
    case Release(film)  => FamilyIndex.Lookups.record(film, Dependency.Aspect.Release)
    case Cast(film)     => FamilyIndex.Lookups.record(film, Dependency.Aspect.Cast)
    case Overview(film) => FamilyIndex.Lookups.record(film, Dependency.Aspect.Overview)
  }
}
