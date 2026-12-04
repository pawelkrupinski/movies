package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.{Evidence, FallbackIds, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, Dependency, Question, VoterFamily}

/** The TMDB films a cluster's own evidence reaches, as the stage's takes and corrections read them: its candidates, its
 *  titles' searches and picks, the venue posters' distances to them, and the records and productions the broadcast
 *  join reads — each read through `evidence` ([[AgreementEvidence]]), the cluster's candidates kept while what they read stands
 *  (`changes`: the answers filed since a version). */
private[agreement] final class AgreementCandidates(evidence: AgreementEvidence, changes: AnswerChanges) {

  /** Each cluster's TMDB candidates, kept while what they read stands ([[ClusterCandidates]]). */
  private[agreement] val clusters = new ClusterCandidates(evidence, changes)
  /** An apply's pass begins: the candidates' filings met in the last one forgotten. */
  private[agreement] def newPass(): Unit = clusters.newPass()
  /** Forget the candidates of every cluster but those `seen`. */
  private[agreement] def forgetAllBut(seen: collection.Set[String]): Unit = clusters.forgetAllBut(seen)

  /** The questions `listing`'s own facts lead the stage to ask ([[AgreementPipeline.questionsOf]], [[AgreementEvidence.questionsOf]]):
   *  its families' over it alone, then its posters ([[TakePosters.postersOf]]). */
  private[agreement] def questionsOf(listing: Listing): Set[Question] = evidence.questionsOf(listing, posters.postersOf)

  /** The venue posters' reading in rounds over keys: a listing's alone ([[TakePosters.postersOf]]), a take's rounds ([[TakePosters.takeRounds]]). */
  private lazy val posters = new TakePosters(evidence, this)
  /** [[TakePosters.takeRounds]]. */
  private[agreement] def takeRounds[R](cluster: AgreementEvidence.Cluster, showing: Seq[Listing])(
      decide: (HeldAnswers, Take.Noting) => R): R =
    posters.takeRounds(cluster, showing)(decide)
}

private[agreement] object AgreementCandidates {
  /** The films the `listings`' own titles pick — as published, as the venue's rules clean them, as they are searched
   *  ([[titlePickQueries]]) — each title search's most popular hit by `search`, a tie picking none: TMDB's evidence of
   *  the title alone, which no feed's facts enter ([[Catalogue.take]]). An answer not held picks nothing. */
  def titlePicks(listings: Seq[Listing], search: CandidateQuery => Answer[Seq[services.identity.vocabulary.Hit]]): Set[Int] =
    titlePickQueries(listings).flatMap { query =>
      search(query).answered.flatMap { hits =>
        val named = hits.filterNot(hit => FallbackIds.isFallback(hit.tmdbId))
        named.maxByOption(_.popularity).filter(best => !named.exists(hit => hit.tmdbId != best.tmdbId && hit.popularity == best.popularity)).map(_.tmdbId)
      }
    }.toSet
  /** The searches whose most popular hit a title picks ([[titlePicks]]): each of the listings' titles, as published, as
   *  cleaned and as searched. */
  def titlePickQueries(listings: Seq[Listing]): Seq[CandidateQuery] =
    listings.flatMap(listing => Seq(listing.title, listing.cleanTitle) ++ listing.searchTitle).map(_.trim).filter(_.nonEmpty).distinct.map(CandidateQuery.Title(_))

  /** The TMDB films the `listings`' own title searches find by `search` ([[titleQueries]]) — the candidates a
   *  poster may name against a model take, read off the answers the model already holds without scoring them again: a
   *  resolver pass per take cost a cold projection 10 GB of allocation over the five corpora (2026-10-06). None while
   *  one of the searches has no answer — or, `answeredOnly`, the films the answered ones find (the synopsis evidence's
   *  namesakes, [[VenueText.synopsisAgainst]]) — and whether one had none. */
  def titledFilms(search: CandidateQuery => Answer[Seq[services.identity.vocabulary.Hit]], listings: Seq[Listing], answeredOnly: Boolean): Titled = {
    val found = titleQueries(listings).map(search)
    val blind = found.contains(Answer.Unknown)
    if (blind && !answeredOnly) Titled(Nil, blind)
    else Titled(found.flatMap(_.answered.getOrElse(Nil)).map(_.tmdbId).filterNot(FallbackIds.isFallback).distinct.sorted, blind)
  }
  /** The searches of the `listings`' own titles, as billed ([[services.identity.measures.IdentityMeasures.searchQueries]]):
   *  TMDB's and IMDb's titled lists of each. */
  def titleQueries(listings: Seq[Listing]): Seq[CandidateQuery] =
    listings.flatMap(listing => services.identity.measures.IdentityMeasures.searchQueries(Evidence.of(listing, None).measured)).distinct
      .flatMap(text => Seq(CandidateQuery.Title(text), CandidateQuery.ImdbTitled(text)))
  /** The films titles' searches find ([[titledFilms]]), and whether a search had no answer (`blind`). */
  final case class Titled(films: Seq[Int], blind: Boolean)

  /** The house productions the listings' search `queries` find among the `families`' answers `held`, in their order
   *  ([[productionsOf]]), and the questions not answered on the way (`gaps`, each noted in `asked`): `Unknown` while one of
   *  them is not attempted yet ([[Agreement.settledBy]]) -- the caller's to read. */
  private[agreement] def productionsIn(queries: Seq[String], families: Seq[VoterFamily], held: VoterFamily => FamilyKeys.Held,
                                       asked: mutable.Set[Question], receipt: Option[mutable.Map[Dependency, Long]],
                                       billsAProduction: String => Boolean = Broadcast.billsAProduction): Productions = {
    val gaps = mutable.ArrayBuffer.empty[Question]
    def noted[A](family: VoterFamily, question: String, answer: Answer[A]): Option[A] = {
      // a verdict's fill reads them: in its receipt, answered or not
      receipt.foreach(_(Dependency.Answer(Question.Family(family, question))) = Dependency.digest(answer))
      if (answer == Answer.Unknown) gaps += Question.Family(family, question)
      answer.answered
    }
    // every family's searches are read in one round, then the records their production hits name in the next: a round a
    // question re-ran the decision over every hit before it (DE 2026-12-03: half a quiet agreement tick), a round a family
    // re-ran it over every family before (DE 2026-12-04: a take's broadcast join decided five times)
    val texts = families.map(family => family -> queries.filterNot(text => family.latinTitlesOnly && !tools.LatinScript.hasLetter(text)))
    HeldAnswers.holdTogether(texts.map { case (family, searched) => () => held(family).holdSearches(searched) })
    val hits  = texts.map { case (family, searched) =>
      family -> searched.flatMap { text =>
        noted(family, FamilyKeys.Titled(family, text).question, held(family).titled(text)).toSeq.flatMap(_.take(FamilyLookups.Records))
          .filter(hit => billsAProduction(hit.title)).map(_.id)
      }.distinct
    }
    HeldAnswers.holdTogether(hits.map { case (family, ids) => () => held(family).holdRecords(ids) })
    val found = hits.flatMap { case (family, ids) =>
      ids.flatMap(hit => noted(family, FamilyKeys.Record(family, hit).question, held(family).record(hit)).flatten.map(_.film))
    }
    asked ++= gaps
    Productions(found, gaps.toSeq)
  }

  /** [[Broadcast.billsAProduction]], each title parsed once: made for one decision, whose every round parses its hits again
   *  otherwise. */
  private[agreement] def billedOnce(): String => Boolean = {
    val billed = mutable.HashMap.empty[String, Boolean]
    title => billed.getOrElseUpdate(title, Broadcast.billsAProduction(title))
  }

  /** The house productions found ([[productionsIn]]), and the questions not answered on the way. */
  private[agreement] final case class Productions(films: Seq[services.identity.measures.Film], gaps: Seq[Question])

}
