package services.identity.agreement

import models.TmdbId
import scala.collection.mutable

import services.identity.IdentityLookups
import services.identity.measures.MeasuredListing
import services.identity.measures.{Evidence, FallbackIds, Listing, ListingShape}
import services.identity.vocabulary.{Answer, CandidateQuery, Dependency, Question, VoterFamily}

/** The TMDB films a cluster's own evidence reaches, as the stage's takes and corrections read them: its candidates, its
 *  titles' searches and picks, the venue posters' distances to them, and the records and productions the broadcast
 *  join reads — each read through `evidence` ([[AgreementEvidence]]), the cluster's candidates kept while what they read stands
 *  (`changes`: the answers filed since a version). */
private[agreement] final class AgreementCandidates(evidence: AgreementEvidence, changes: AnswerChanges) {
  import evidence.{looked, venues, settled}

  /** Each cluster's TMDB candidates, kept while what they read stands ([[ClusterCandidates]]). */
  private[agreement] val clusters = new ClusterCandidates(evidence, changes)
  /** An apply's pass begins: the candidates' filings met in the last one forgotten. */
  private[agreement] def newPass(): Unit = clusters.newPass()
  /** Forget the candidates of every cluster but those `seen`. */
  private[agreement] def forgetAllBut(seen: collection.Set[String]): Unit = clusters.forgetAllBut(seen)

  /** The listing as the model measures it, its venue's detail page read: what the broadcast join reads. */
  private[agreement] def measured(listing: Listing): MeasuredListing = Evidence.of(listing, venues.detail(listing).answered.flatten).measured
  /** Is a record of the billed work dated by its year alone, its day still to be read before the broadcast join decides
   *  ([[waitsOn]])? What the stage's take and the fill's `broadcast.take` signal both wait on. */
  private[agreement] def undatedOf(lookups: IdentityLookups): TmdbId => Boolean =
    film => lookups.releaseDay(film).isAwaited && waitsOn(film)

  /** The broadcast join ([[Broadcast.take]]) of the cluster's listings, as the model measures them ([[measured]]), over
   *  the `records` its evidence reaches — the house productions read for a production's credit ([[productionsOf]],
   *  gaps noted in `asked`) and a record dated by its year alone read again (`undated`) before the day decides. */
  private[agreement] def broadcastOf(listings: Seq[Listing], records: Seq[(TmdbId, services.identity.measures.Film)], asked: mutable.Set[Question],
                                     undated: TmdbId => Boolean): Either[Seq[TmdbId], Option[Broadcast.Taken]] =
    Broadcast.take(listings, measured, records, () => productionsOf(listings, asked, receipt = None))(undated)

  /** The candidates of a relay whose listings link a listings site's catalogue entry as their page, read as the venues
   *  bill them — the entry's facts left out: Flicks links an encore to an old season's page, whose year denies the
   *  broadcast's record before its day is read (UK "MetOpera: Samson et Dalila", 8 December 2026, linked to the
   *  2018–19 page). None for a cluster whose listings bill no stage work or link no such page, nor while a search the
   *  read asks has no answer. */
  private[agreement] def uncatalogued(listings: Seq[Listing], lookups: IdentityLookups): Seq[TmdbId] =
    if !AgreementCandidates.catalogueLinkedRelay(listings) then Nil
    // the catalogue-blind resolve's answers are read up front, in its rounds: a gap among them reads no film
    else evidence.knownNodesOf(listings, new CatalogueBlind(lookups)).fold(Seq.empty[TmdbId])(ClusterCandidates.filmsOf)

  /** The house productions the families hold of the works the listings bill, as their searches by the listings' own
   *  titles find them — each search's first [[FamilyLookups.Records]] hits whose title bills a house beside a work, their
   *  records read — for the broadcast join's credit of a production ([[Broadcast]]); `Unknown`, each gap noted in
   *  `asked`, while one is not answered — and not attempted: one attempted is read as no production ([[settled]]). Read only for a relay whose banner spells another house than a record it fits.
   *  `receipt`, a verdict's where it reads them, notes each. */
  private[agreement] def productionsOf(listings: Seq[Listing], asked: mutable.Set[Question], receipt: Option[mutable.Map[Dependency, Long]]): Answer[Seq[services.identity.measures.Film]] = {
    val queries = listings.flatMap(listing => services.identity.measures.IdentityMeasures.searchQueries(measured(listing))).distinct
    val answers = evidence.answers
    val found   = AgreementCandidates.productionsIn(queries, answers.familiesInOrder.map(_._1),
      [A] => (keys: Seq[FamilyKeys.FamilyKey[A]]) => keys.map(_.readFrom(answers)), asked, receipt)
    if found.gaps.exists(gap => settled(gap, Answer.Unknown).isAwaited) then Answer.Unknown else Answer.Known(found.films)
  }

  /** Does the take still wait on a record's day: its read again not attempted yet — the question memory's say (an answer
   *  filed is marked as one), never whether this stage asked it (docs/design/identity-no-drift.md)? No clock: the settle
   *  rule's (docs/design/identity-questions.md, step 4). A record TMDB still dates by its year once read again is taken as
   *  dating none: one read, never a loop. */
  private[agreement] def waitsOn(film: TmdbId): Boolean = !evidence.attempted(Question.Record(film))

  /** The questions `listing`'s own facts lead the stage to ask ([[AgreementPipeline.questionsOf]], [[AgreementEvidence.questionsOf]]):
   *  its families' over it alone, then its posters ([[TakePosters.postersOf]]). */
  private[agreement] def questionsOf(listing: Listing): Set[Question] = evidence.questionsOf(listing, posters.postersOf)

  /** The venue posters' reading in rounds over keys: a listing's alone ([[TakePosters.postersOf]]), a take's rounds ([[TakePosters.takeRounds]]). */
  private lazy val posters = new TakePosters(evidence, this)
  /** [[TakePosters.takeRounds]]. */
  private[agreement] def takeRounds[R](cluster: AgreementEvidence.Cluster, showing: Seq[Listing])(
      decide: (HeldAnswers, Take.Noting) => R): R =
    posters.takeRounds(cluster, showing)(decide)

  /** The TMDB films the cluster's own evidence reaches, none denied ([[ClusterCandidates.read]]), what they read noted in
   *  no receipt: as a take reads them. */
  private[agreement] def candidatesOf(id: String, digest: Long, listings: Seq[Listing]): Seq[TmdbId] = clusters.read(id, digest, listings).films

  /** The films the listings' own titles pick — as published, as the venue's rules clean them, as they are searched — each
   *  title search's most popular hit, a tie picking none: TMDB's evidence of the title alone, which no feed's facts
   *  enter ([[Catalogue.take]]). An answer not held picks nothing. */
  private[agreement] def titlePicks(listings: Seq[Listing]): Set[TmdbId] =
    looked.fold(Set.empty[TmdbId]) { lookups =>
      listings.flatMap(listing => Seq(listing.title, listing.cleanTitle) ++ listing.searchTitle).map(_.trim).filter(_.nonEmpty).distinct.flatMap { text =>
        lookups.candidates(CandidateQuery.Title(text)).answered.flatMap { hits =>
          val named = hits.filterNot(hit => FallbackIds.isFallback(hit.tmdbId))
          named.maxByOption(_.popularity).filter(best => !named.exists(hit => hit.tmdbId != best.tmdbId && hit.popularity == best.popularity)).map(_.tmdbId)
        }
      }.toSet
    }
}

private[agreement] object AgreementCandidates {
  /** Whether `listings` bill a stage work and one links a listings site's catalogue entry as its page: a relay whose
   *  candidates are read without that entry's facts ([[AgreementCandidates.uncatalogued]]). */
  def catalogueLinkedRelay(listings: Seq[Listing]): Boolean =
    listings.exists(ListingShape.stagesAWork) && listings.exists(_.page.exists(services.identity.measures.SourceReliability.listingsSiteEntry))

  /** The TMDB films the `listings`' own title searches find by `search` ([[titleQueries]]) — the candidates a
   *  poster may name against a model take, read off the answers the model already holds without scoring them again: a
   *  resolver pass per take cost a cold projection 10 GB of allocation over the five corpora (2026-10-06). None while
   *  one of the searches has no answer, and whether one had none. */
  def titledFilms(search: CandidateQuery => Answer[Seq[services.identity.vocabulary.Hit]], listings: Seq[Listing]): Titled = {
    val titled = answeredTitledFilms(search, listings)
    if titled.blind then Titled(Nil, titled.blind) else titled
  }

  /** [[titledFilms]], the films the answered searches find even where another has no answer (the synopsis evidence's
   *  namesakes, [[VenueText.synopsisAgainst]]). */
  def answeredTitledFilms(search: CandidateQuery => Answer[Seq[services.identity.vocabulary.Hit]], listings: Seq[Listing]): Titled = {
    val found = titleQueries(listings).map(search)
    Titled(found.flatMap(_.answered.getOrElse(Nil)).map(_.tmdbId).filterNot(FallbackIds.isFallback).distinct.sorted, found.contains(Answer.Unknown))
  }
  /** The searches of the `listings`' own titles, as billed ([[services.identity.measures.IdentityMeasures.searchQueries]]):
   *  TMDB's and IMDb's titled lists of each. */
  def titleQueries(listings: Seq[Listing]): Seq[CandidateQuery] =
    listings.flatMap(listing => services.identity.measures.IdentityMeasures.searchQueries(Evidence.of(listing, None).measured)).distinct
      .flatMap(text => Seq(CandidateQuery.Title(text), CandidateQuery.ImdbTitled(text)))
  /** The films titles' searches find ([[titledFilms]]), and whether a search had no answer (`blind`). */
  final case class Titled(films: Seq[TmdbId], blind: Boolean)

  /** The house productions the listings' search `queries` find among the `families`' answers, in their order
   *  ([[productionsOf]]), read first in two batched reads by `read`: every family's searches, then the records their
   *  production hits name -- each search's first [[FamilyLookups.Records]] hits whose title bills a house beside a work.
   *  With them the questions not answered on the way (`gaps`, each noted in `asked`): `Unknown` while one of them is not
   *  attempted yet ([[Agreement.settledBy]]) -- the caller's to read. `receipt`, a verdict's where it reads them, notes
   *  each answer read. */
  private[agreement] def productionsIn(queries: Seq[String], families: Seq[VoterFamily], read: FamilyKeys.Read,
                                       asked: mutable.Set[Question], receipt: Option[mutable.Map[Dependency, Long]],
                                       billsAProduction: String => Boolean = Broadcast.billsAProduction): Productions = {
    val searches = families.flatMap(family =>
      queries.filterNot(text => family.latinTitlesOnly && !tools.LatinScript.hasLetter(text)).map(FamilyKeys.Titled(family, _)))
    val searched = searches.zip(read(searches))
    val hits     = searched.flatMap { case (search, answer) => answer.answered.toSeq.flatMap(_.take(FamilyLookups.Records)).map(search.family -> _) }
    // each title parsed once, however many searches find it (DE 2026-12-04: parsed once a hit, +2 MB a quiet tick)
    val billing  = hits.map(_._2.title).distinct.filter(billsAProduction).toSet
    val records  = hits.collect { case (family, hit) if billing(hit.title) => FamilyKeys.Record(family, hit.id) }.distinct
    val recorded = records.zip(read(records))
    val answers  = searched ++ recorded
    // a verdict's fill reads them: in its receipt, answered or not
    receipt.foreach(noted => answers.foreach { case (key, answer) => noted(Dependency.Answer(Question.Family(key.family, key.question))) = Dependency.digest(answer) })
    val gaps = answers.collect { case (key, Answer.Unknown) => Question.Family(key.family, key.question) }
    asked ++= gaps
    Productions(recorded.flatMap(_._2.answered.flatten.map(_.film)), gaps)
  }

  /** The house productions found ([[productionsIn]]), and the questions not answered on the way. */
  private[agreement] final case class Productions(films: Seq[services.identity.measures.Film], gaps: Seq[Question])

}
