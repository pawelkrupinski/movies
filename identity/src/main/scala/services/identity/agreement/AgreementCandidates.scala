package services.identity.agreement

import scala.collection.mutable

import services.identity.IdentityLookups
import services.identity.measures.MeasuredListing
import services.identity.measures.{Evidence, FallbackIds, Listing, ListingShape, PosterEvidence}
import services.identity.vocabulary.{Answer, CandidateQuery, Dependency, PosterAnswers, PosterHash, PosterQuestion, Question, VoterFamily}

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

  /** The broadcast join of a relay a MODEL take is corrected by ([[RelayCorrection]]) over the `records` its evidence
   *  reaches: no film database's productions read, a record of the billed work stored with its year alone read again
   *  ([[undatedOf]], through `tmdb`) before the day decides — what it waits on noted in `asked`; none while TMDB is not read. */
  private[agreement] def relayTakeOf(listings: Seq[Listing], records: Seq[(Int, services.identity.measures.Film)],
                                     asked: mutable.Set[Question], tmdb: Option[IdentityLookups]): Option[Broadcast.Taken] =
    tmdb.flatMap(lookups => Broadcast.take(listings, measured, records)(undatedOf(lookups)).left.map(asked ++= _.map(Question.Record(_))).toOption.flatten)

  /** Why a relay's take of `taken` is not the production its venues screen ([[Broadcast.superseded]]), its listings
   *  measured as they bill it, no venue page read; `others`, the other records its titles find, read only once the rest
   *  holds. */
  private[agreement] def supersededBy(listings: Seq[Listing], taken: services.identity.measures.Film,
                                      others: => Seq[(Int, services.identity.measures.Film)]): Option[String] =
    Broadcast.superseded(listings, listing => Evidence.of(listing, None).measured, taken, others)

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

  /** `answer`, `hashes`' to the poster `question`, the question noted in `asked` while it is `Unknown` or stale: a stale
   *  answer is read, and asked again; one attempted and not answered is read as `absent` ([[settled]], then
   *  [[Answer.failedAs]]). */
  private[agreement] def posterRead[A](question: PosterQuestion, answer: Answer[A], absent: => A, hashes: PosterAnswers,
                            asked: mutable.Set[Question]): Answer[A] = {
    if (answer == Answer.Unknown || !hashes.fresh(question)) asked += Question.Poster(question)
    settled(Question.Poster(question), answer).failedAs(absent)
  }

  /** The questions `listing`'s own facts lead the stage to ask ([[AgreementPipeline.questionsOf]], [[AgreementEvidence.questionsOf]]):
   *  its families' over it alone, then its posters ([[postersOf]]). */
  private[agreement] def questionsOf(listing: Listing): Set[Question] = evidence.questionsOf(listing, postersOf)

  /** The posters `listing` ALONE leads the stage to ask while they are not hashed, noted in `asked`: its venue poster,
   *  then those of the films its own searches find ([[AgreementPipeline.questionsOf]]). None of the films while a search
   *  is unanswered: the search is a question already, and the posters its answer leads to are asked once it is
   *  (ModelInputGate's askLedTo); the id and digest key only the cluster's cache, unread. */
  private[agreement] def postersOf(listing: Listing, asked: mutable.Set[Question], hashes: PosterAnswers, tmdb: Option[IdentityLookups]): Unit =
    posterDistances(tmdb)("", 0L, Seq(listing), Seq(listing).filter(PosterEvidence.shows), also = None, asked,
      candidates = (_, _, alone) => tmdb.flatMap(searchedFilms(alone, _)).getOrElse(Nil), hashes = hashes)

  /** The nearest each of the cluster's candidates (and `also`, the film the families agree on) comes to each of its
   *  venue posters — none where no listing shows one; `Unknown`, each poster not hashed yet noted in `asked`, while one
   *  is not. A candidate numbering another edition than a listing showing a poster is not compared
   *  ([[PosterEvidence.editionsApart]]), its record read through `tmdb`. */
  private[agreement] def lookedPosterDistances(id: String, digest: Long, listings: Seq[Listing], showing: Seq[Listing], also: Option[Int],
                              asked: mutable.Set[Question], hashes: PosterAnswers): Answer[Seq[Map[Int, Option[Int]]]] =
    posterDistances(looked)(id, digest, listings, showing, also, asked, candidatesOf, hashes)

  /** [[lookedPosterDistances]], the candidates' records read through `tmdb` and the candidates `candidates` names. */
  private[agreement] def posterDistances(tmdb: Option[IdentityLookups])(id: String, digest: Long, listings: Seq[Listing], showing: Seq[Listing],
                              also: Option[Int], asked: mutable.Set[Question], candidates: (String, Long, Seq[Listing]) => Seq[Int],
                              hashes: PosterAnswers): Answer[Seq[Map[Int, Option[Int]]]] = {
    val urls = PosterEvidence.urlsShown(showing)
    if (urls.isEmpty || !evidence.hasTmdb) Answer.Known(Nil)
    else {
      val venue = urls.map(url => url -> posterRead(PosterQuestion.Venue(url), hashes.venue(url), None, hashes, asked))
      if (venue.exists(_._2 == Answer.Unknown)) Answer.Unknown
      else {
        val shown: Seq[PosterHash] = venue.flatMap(_._2.answered.flatten)
        if (shown.isEmpty) Answer.Known(Nil)
        else filmDistances(id, digest, listings, showing, also, shown, asked, candidates, hashes, tmdb)
      }
    }
  }

  /** The nearest each candidate of the cluster (and `also`) comes to each venue poster `shown` — a candidate numbering
   *  another edition than a listing showing a poster left out; `Unknown`, each poster not hashed yet noted in `asked`,
   *  while one is not. */
  private def filmDistances(id: String, digest: Long, listings: Seq[Listing], shows: Seq[Listing], also: Option[Int], shown: Seq[PosterHash],
                            asked: mutable.Set[Question], candidates: (String, Long, Seq[Listing]) => Seq[Int],
                            hashes: PosterAnswers, tmdb: Option[IdentityLookups]): Answer[Seq[Map[Int, Option[Int]]]] = {
    val showing = shows.filter(_.poster.isDefined)
    def apart(film: Int) = tmdb.flatMap(_.film(film).answered.flatten).exists(record => showing.exists(PosterEvidence.editionsApart(_, record)))
    val films  = (candidates(id, digest, listings).filterNot(apart) ++ also.filterNot(FallbackIds.isFallback)).distinct
    val filmHashes = films.map(film => film -> posterRead(PosterQuestion.Film(film), hashes.film(film), Nil, hashes, asked))
    if (filmHashes.exists(_._2 == Answer.Unknown)) Answer.Unknown
    else Answer.Known(shown.map(poster => filmHashes.map { case (film, answer) => film -> PosterEvidence.nearest(Seq(poster), answer.answered.getOrElse(Nil)) }.toMap))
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
  /** The TMDB films the `listings`' own title searches find through `lookups` ([[titleQueries]]) — the candidates a
   *  poster may name against a model take, read off the answers the model already holds without scoring them again: a
   *  resolver pass per take cost a cold projection 10 GB of allocation over the five corpora (2026-10-06). None while
   *  one of the searches has no answer — or, `answeredOnly`, the films the answered ones find (the synopsis evidence's
   *  namesakes, [[VenueText.synopsisAgainst]]) — and whether one had none. */
  def titledFilms(lookups: IdentityLookups, listings: Seq[Listing], answeredOnly: Boolean): Titled = {
    val found = titleQueries(listings).map(lookups.candidates)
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
