package services.identity.agreement

import scala.collection.mutable

import services.identity.IdentityLookups
import services.identity.measures.MeasuredListing
import services.identity.measures.{Evidence, FallbackIds, Listing, ListingShape, PosterEvidence}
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
  private[agreement] def undatedOf(lookups: IdentityLookups): Int => Boolean =
    film => lookups.releaseDay(film).isAwaited && waitsOn(film)

  /** The broadcast join ([[Broadcast.take]]) of the cluster's listings, as the model measures them ([[measured]]), over
   *  the `records` its evidence reaches — the house productions read for a production's credit ([[productionsOf]],
   *  gaps noted in `asked`) and a record dated by its year alone read again (`undated`) before the day decides. */
  private[agreement] def broadcastOf(listings: Seq[Listing], records: Seq[(Int, services.identity.measures.Film)], asked: mutable.Set[Question],
                                     undated: Int => Boolean): Either[Seq[Int], Option[Broadcast.Taken]] =
    Broadcast.take(listings, measured, records, () => productionsOf(listings, asked, receipt = None))(undated)

  /** The candidates of a relay whose listings link a listings site's catalogue entry as their page, read as the venues
   *  bill them — the entry's facts left out: Flicks links an encore to an old season's page, whose year denies the
   *  broadcast's record before its day is read (UK "MetOpera: Samson et Dalila", 8 December 2026, linked to the
   *  2018–19 page). None for a cluster whose listings bill no stage work or link no such page, nor while a search the
   *  read asks has no answer. */
  private[agreement] def uncatalogued(listings: Seq[Listing], lookups: IdentityLookups): Seq[Int] =
    if (!listings.exists(ListingShape.stagesAWork) || !listings.exists(_.page.exists(services.identity.measures.SourceReliability.listingsSiteEntry))) Nil
    else {
      searchedFilms(listings, new CatalogueBlind(lookups)).getOrElse(Nil)
    }

  /** The house productions the families hold of the works the listings bill, as their searches by the listings' own
   *  titles find them — each search's first [[FamilyLookups.Records]] hits whose title bills a house beside a work, their
   *  records read — for the broadcast join's credit of a production ([[Broadcast]]); `Unknown`, each gap noted in
   *  `asked`, while one is not answered — and not attempted: one attempted is read as no production ([[settled]]). Read only for a relay whose banner spells another house than a record it fits.
   *  `receipt`, a verdict's where it reads them, notes each. */
  private[agreement] def productionsOf(listings: Seq[Listing], asked: mutable.Set[Question], receipt: Option[mutable.Map[Dependency, Long]]): Answer[Seq[services.identity.measures.Film]] = {
    val queries = listings.flatMap(listing => services.identity.measures.IdentityMeasures.searchQueries(measured(listing))).distinct
    val answers = evidence.answers
    // each hit's title parsed once however many rounds the decision takes
    val bills   = AgreementCandidates.billedOnce()
    val found   = FamilyKeys.decidedOver(answers)(AgreementCandidates.productionsIn(queries, answers.familiesInOrder.map(_._1), _, asked, receipt, bills))
    if (found.gaps.exists(gap => settled(gap, Answer.Unknown).isAwaited)) Answer.Unknown else Answer.Known(found.films)
  }

  /** Does the take still wait on a record's day: its read again not attempted yet — the question memory's say (an answer
   *  filed is marked as one), never whether this stage asked it (docs/design/identity-no-drift.md)? No clock: the settle
   *  rule's (docs/design/identity-questions.md, step 4). A record TMDB still dates by its year once read again is taken as
   *  dating none: one read, never a loop. */
  private[agreement] def waitsOn(film: Int): Boolean = !evidence.attempted(Question.Record(film))

  /** The questions `listing`'s own facts lead the stage to ask ([[AgreementPipeline.questionsOf]], [[AgreementEvidence.questionsOf]]):
   *  its families' over it alone, then its posters ([[postersOf]]). */
  private[agreement] def questionsOf(listing: Listing): Set[Question] = evidence.questionsOf(listing, postersOf)

  /** The posters `listing` ALONE leads the stage to ask while they are not hashed, noted in `asked`: its venue poster,
   *  then those of the films its own searches find ([[AgreementPipeline.questionsOf]]), as `alone` holds them -- decided
   *  in rounds over its keys ([[AgreementCandidates.distancesOver]]), the films its searches find read as the model's
   *  resolver reads them, over TMDB's lookups as keys ([[HeldLookups.knownIn]]). None of the films while a search is
   *  unanswered: the search is a question already, and the posters its answer leads to are asked once it is
   *  (ModelInputGate's askLedTo). */
  private[agreement] def postersOf(listing: Listing, asked: mutable.Set[Question], alone: AgreementSnapshot): Unit =
    asked ++= HeldAnswers.rounds(KeySource.read(evidence.over(alone))) { held =>
      AgreementCandidates.distancesOver(held, evidence.hasTmdb, Seq(listing).filter(PosterEvidence.shows), also = None)(
        HeldLookups.knownIn(held)(tmdb => ClusterCandidates.filmsOf(evidence.nodesOf(Seq(listing), tmdb))).value.getOrElse(Nil))._2
    }._1

  /** Where a take reads its keys: the stage's shared ones, and the clusters' candidates ([[CorrectionKeySource.Candidates]]). */
  private lazy val takeKeys = new CorrectionKeySource(evidence, this)

  /** The nearest each of the `cluster`'s candidates (and `also`, the film the families agree on) comes to each of its
   *  venue posters ([[PosterReading.distances]]), decided in rounds over its keys as the apply's answers hold them
   *  ([[AgreementCandidates.distancesOver]]): the posters, the cluster's candidates and TMDB's records of them. */
  private[agreement] def takeDistances(cluster: AgreementEvidence.Cluster, showing: Seq[Listing], also: Option[Int],
                              asked: mutable.Set[Question]): Answer[Seq[Map[Int, Option[Int]]]] = {
    val (distances, asking) = HeldAnswers.rounds(KeySource.read(takeKeys)) { held =>
      AgreementCandidates.distancesOver(held, evidence.hasTmdb, showing, also)(held(CorrectionKeySource.Candidates(cluster)).films)
    }._1
    asked ++= asking
    distances
  }

  /** The TMDB films the listings' own evidence reaches, none denied and no fallback id — None while a search they ask
   *  has no answer. */
  private[agreement] def searchedFilms(listings: Seq[Listing], lookups: IdentityLookups): Option[Seq[Int]] =
    evidence.knownNodesOf(listings, lookups).map(ClusterCandidates.filmsOf)

  /** The TMDB films the cluster's own evidence reaches, none denied ([[ClusterCandidates.read]]), what they read noted in
   *  no receipt: as a take reads them. */
  private[agreement] def candidatesOf(id: String, digest: Long, listings: Seq[Listing]): Seq[Int] = clusters.read(id, digest, listings).films

  /** The films the listings' own titles pick — as published, as the venue's rules clean them, as they are searched — each
   *  title search's most popular hit, a tie picking none: TMDB's evidence of the title alone, which no feed's facts
   *  enter ([[Catalogue.take]]). An answer not held picks nothing. */
  private[agreement] def titlePicks(listings: Seq[Listing]): Set[Int] =
    looked.fold(Set.empty[Int]) { lookups =>
      listings.flatMap(listing => Seq(listing.title, listing.cleanTitle) ++ listing.searchTitle).map(_.trim).filter(_.nonEmpty).distinct.flatMap { text =>
        lookups.candidates(CandidateQuery.Title(text)).answered.flatMap { hits =>
          val named = hits.filterNot(hit => FallbackIds.isFallback(hit.tmdbId))
          named.maxByOption(_.popularity).filter(best => !named.exists(hit => hit.tmdbId != best.tmdbId && hit.popularity == best.popularity)).map(_.tmdbId)
        }
      }.toSet
    }
}

private[agreement] object AgreementCandidates {
  /** The nearest each of a cluster's `candidates` (read only where a venue poster is shown) and `also` come to each of the
   *  venue posters `showing` show ([[PosterReading.distances]]), over what `held` holds: the posters, the question memory's
   *  say on them, and TMDB's records of the candidates ([[HeldLookups.Record]], all held a round at once) -- a function of
   *  `held`, with the posters it asks. */
  private[agreement] def distancesOver(held: HeldAnswers, hasTmdb: Boolean, showing: Seq[Listing], also: Option[Int])(
      candidates: => Seq[Int]): (Answer[Seq[Map[Int, Option[Int]]]], Set[Question]) = {
    val asking = mutable.Set.empty[Question]
    val tmdb   = new HeldLookups(held, Dependency.Via.Tmdb, mutable.Map.empty)
    val records: Seq[Int] => Int => Option[services.identity.measures.Film] = films => {
      held.hold(films.map(HeldLookups.Record(Dependency.Via.Tmdb, _)))
      tmdb.record(_).answered.flatten
    }
    (new PosterReading(held).distances(hasTmdb, records)(showing, also, asking, candidates), asking.toSet)
  }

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
    // a family's searches are read in one round, then the records their production hits name in the next: a round a
    // question re-ran the decision over every hit before it (DE 2026-12-03: half a quiet agreement tick)
    val found = families.flatMap { family =>
      val texts = queries.filterNot(text => family.latinTitlesOnly && !tools.LatinScript.hasLetter(text))
      held(family).holdSearches(texts)
      val hits  = texts.flatMap { text =>
        noted(family, FamilyKeys.Titled(family, text).question, held(family).titled(text)).toSeq.flatMap(_.take(FamilyLookups.Records))
          .filter(hit => billsAProduction(hit.title)).map(_.id)
      }.distinct
      held(family).holdRecords(hits)
      hits.flatMap(hit => noted(family, FamilyKeys.Record(family, hit).question, held(family).record(hit)).flatten.map(_.film))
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
