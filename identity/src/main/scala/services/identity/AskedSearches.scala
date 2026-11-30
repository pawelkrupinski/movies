package services.identity

import services.identity.vocabulary.{Answer, CandidateQuery, Hit, ObservationReads, Question}

/** `inner`, each TMDB search asked inside `reads`' asking of it ([[ObservationReads.asking]]): every store document the
 *  search reads — its root, and each film, person, find and suggestion below it — is filed under the search, so a filing
 *  of any of them names it ([[ObservationReads.changedBy]]). The agreement stage's TMDB lookups, over its own index
 *  (`agreement.SearchFilingShadow`); every other question is forwarded untracked. Two threads asking one search at once
 *  each read all of its documents under it, so neither drops what the other's read filed. */
final class AskedSearches(inner: IdentityLookups, reads: ObservationReads) extends ForwardingIdentityLookups(inner) {
  override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = reads.asking(Question.Candidate(query))(inner.candidates(query))
}
