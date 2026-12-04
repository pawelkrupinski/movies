package services.identity.agreement

import services.identity.measures.Listing
import services.identity.vocabulary.{DetailFacts, Dependency, ProseWords}

/** What a cluster's VENUES say of it in their own words — each listing's synopsis and cast, and its venue's detail
 *  page's — none of a listing whose facts a feed catalogue states, whose text describes the catalogue's own entry, maybe
 *  another film than the venue's ([[services.identity.measures.SourceReliability]]): the people the cast evidence reads
 *  ([[VenueText.names]], over the pages a decision holds) and the synopsis that refuses an agreed or filled film
 *  ([[synopsisAgainst]]), read as a take's rounds hold them, where there is a TMDB (`hasTmdb`). */
private[agreement] final class VenueText(hasTmdb: Boolean) {
  import HeldLookups.{Cast, Overview, Record}

  /** Why the venues' own synopses refuse `film` ([[SynopsisEvidence.veto]]): they name, among the TMDB descriptions of the
   *  `cluster`'s candidates, another's over its own. None where no venue text or no description of `film` is known: the
   *  descriptions are read as the cast is, never waited on. The venue's words are those of its listings and their detail
   *  pages, none of a listing whose facts a feed catalogue states, as [[VenueText.names]] reads them. Decided over what
   *  the take's rounds hold (`held`): the pages, the candidates or the titles' searches, the descriptions, the cast and
   *  the records, each a round at once. */
  def synopsisAgainst(held: HeldAnswers, cluster: AgreementEvidence.Cluster, film: Int): Option[String] =
    Option.when(hasTmdb)(cluster.listings).flatMap { listings =>
      val own = VenueText.ownText(listings)
      held.hold(own.map(HeldLookups.Page(Dependency.Via.Venues, _)))
      val venue = own.foldLeft(ProseWords.None) { (words, listing) =>
        words ++ listing.words ++ VenueText.pageIn(held)(listing).fold(ProseWords.None)(_.words)
      }
      Option.when(venue.nonEmpty)(()).flatMap(_ => descriptionIn(held, film)).flatMap { own =>
        val others = VenueText.namesakesIn(held, cluster).distinct.filter(_ != film)
        held.hold(others.map(Overview(Dependency.Via.Tmdb, _)))
        val namesakes = others.flatMap(other => descriptionIn(held, other).map(other -> _))
        held.hold(Cast(Dependency.Via.Tmdb, film) +: (film +: namesakes.map(_._1)).map(Record(Dependency.Via.Tmdb, _)))
        val people = ProseWords.ofWords(held(Cast(Dependency.Via.Tmdb, film)).answered.flatten.getOrElse(Nil) ++
          recordIn(held, film).flatMap(_.directors).getOrElse(Nil))
        val titles = ProseWords.ofWords(listings.flatMap(listing => Seq(listing.rawTitle, listing.title, listing.cleanTitle)) ++
          (film +: namesakes.map(_._1)).flatMap(recordIn(held, _).toSeq.flatMap(_.titles)))
        SynopsisEvidence.veto(venue, own, people, namesakes, titles).map { case (other, shared) =>
          def titled(of: Int) = recordIn(held, of).fold(s"tmdb $of")(_.titled)
          s"no agreement on ${titled(film)}: the venue's synopsis names $shared words of ${titled(other)}'s TMDB description and none of its own"
        }
      }
    }

  /** TMDB's description of `film` as held, if known and not empty. */
  private def descriptionIn(held: HeldAnswers, film: Int): Option[ProseWords] =
    held(Overview(Dependency.Via.Tmdb, film)).answered.flatten.filter(_.nonEmpty)

  /** TMDB's record of `film` as held, if known. */
  private def recordIn(held: HeldAnswers, film: Int): Option[services.identity.measures.Film] =
    held(Record(Dependency.Via.Tmdb, film)).answered.flatten
}

private[agreement] object VenueText {
  /** `listing`'s venue page as `held` holds it, read of the venues' lookups. */
  def pageIn(held: HeldAnswers)(listing: Listing): Option[DetailFacts] =
    held(HeldLookups.Page(Dependency.Via.Venues, listing)).answered.flatten

  /** The films a synopsis may name against a take of `cluster`, as `held` holds them: its candidates
   *  ([[CorrectionKeySource.Candidates]]), else what its titles' searches answered, held in one round -- a search not
   *  answered yet (a gap the model's resolve met) leaves the candidates unread, and a namesake its other searches found
   *  is a namesake still ([[AgreementCandidates.titledFilms]]). */
  private def namesakesIn(held: HeldAnswers, cluster: AgreementEvidence.Cluster): Seq[Int] =
    Some(held(CorrectionKeySource.Candidates(cluster)).films).filter(_.nonEmpty).getOrElse {
      val searches = AgreementCandidates.titleQueries(cluster.listings).map(HeldLookups.Search(Dependency.Via.Tmdb, _))
      held.hold(searches)
      AgreementCandidates.titledFilms(query => held(HeldLookups.Search(Dependency.Via.Tmdb, query)), cluster.listings, answeredOnly = true).films
    }

  /** The people the listings' VENUES name — each listing's own synopsis and cast, and its venue's detail page's (`pageOf`)
   *  — that the cast evidence reads ([[services.identity.CastEvidence]]): none of a listing whose facts a feed catalogue
   *  states, whose text describes the catalogue's own entry, maybe another film than the venue's. */
  def names(listings: Seq[Listing], pageOf: Listing => Option[DetailFacts]): services.identity.vocabulary.VenueNames =
    ownText(listings).foldLeft(services.identity.vocabulary.VenueNames.None) { (named, listing) =>
      named ++ listing.names ++ pageOf(listing).fold(services.identity.vocabulary.VenueNames.None)(_.names)
    }

  /** The listings whose text is their VENUE's own — none whose facts a feed catalogue states, its text describing the
   *  catalogue's entry ([[services.identity.SourceReliability]]). */
  def ownText(listings: Seq[Listing]): Seq[Listing] =
    listings.filter(services.identity.measures.SourceReliability.decides(_, services.identity.measures.SourceReliability.Fact.Names))
}
