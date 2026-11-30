package services.identity

/**
 * An [[AnswerSource]] over [[IdentityLookups]]: each round's questions announced to the lookups at once
 * ([[IdentityLookups.prefetch]], one kind a prefetch as the lookups' phases expect: pages, then searches, then records),
 * then each asked once, in the order given. The one place a resolve's rounds touch the lookups.
 */
final class LookupsAnswerSource(lookups: IdentityLookups) extends AnswerSource {
  def numbersFilmsByTmdbId: Boolean = lookups.numbersFilmsByTmdbId

  def fetch(questions: AnswerSource.Questions): AnswerSnapshot = {
    val detailed = questions.pages.map(listing => listing.key -> lookups.hasDetail(listing)).toMap
    val withPage = questions.pages.filter(listing => detailed(listing.key))
    val pages    = LookupsAnswerSource.asked(withPage.distinctBy(AnswerSnapshot.Page.of))(lookups.prefetch(Nil, Nil, _))(lookups.detail)
    val searches = LookupsAnswerSource.asked(questions.searches)(lookups.prefetch(_, Nil, Nil))(lookups.candidates)
    val records  = LookupsAnswerSource.asked(questions.records)(lookups.prefetch(Nil, _, Nil))(lookups.film)
    AnswerSnapshot(searches, records, pages.map { case (listing, answer) => AnswerSnapshot.Page.of(listing) -> answer }, detailed)
  }
}

private object LookupsAnswerSource {
  /** `questions` announced to the lookups together, then each asked: none announced, none asked, when there are none. */
  def asked[Q, A](questions: Seq[Q])(announce: Seq[Q] => Unit)(ask: Q => A): Map[Q, A] =
    if (questions.isEmpty) Map.empty
    else { announce(questions); questions.map(question => question -> ask(question)).toMap }
}
