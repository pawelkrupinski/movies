package services.identity.agreement

import scala.collection.mutable

import services.identity.agreement.StageWaits.ClusterWait
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.vocabulary.{Answer, Question, VoterFamily}

/** The stage's takes of a cluster the model left unmatched, one class a take kind: the film the families agree on
 *  ([[AgreedTake]]), else the first of [[AgreementTakes.FallThrough]] to take one — the venue posters' vote
 *  ([[PosterVoteTake]]), the broadcast its screening days name ([[BroadcastTake]]), a fill rule's ([[FillTake]]) and its
 *  catalogue ids' ([[CatalogueTake]]); the agreed and the filled film each refused where a venue's synopsis names
 *  another's description ([[VenueText]]), the agreed one where its billing names the film as one piece beside another
 *  thing. Each reads through `evidence` ([[AgreementEvidence]]) and the cluster's `candidates`, the fill by the selected
 *  `rules`; a film TMDB holds no record of stands on the first of `identities` that names it, and the listings'
 *  catalogue ids are read from the apply's answers ([[AgreementSnapshot]]). */
private[agreement] final class AgreementTakes(evidence: AgreementEvidence, candidates: AgreementCandidates, rules: services.identity.agreement.UnifiedRules,
                                             identities: Seq[VoterFamily]) {
  import AgreementTakes.taking

  private val venueText   = new VenueText(evidence.hasTmdb)
  private val agreed      = new AgreedTake(venueText, identities)
  private val posterVotes = new PosterVoteTake(evidence.hasTmdb)
  private val broadcasts  = new BroadcastTake(evidence)
  private val fills       = new FillTake(evidence, rules, venueText)
  private val catalogues  = new CatalogueTake(evidence.hasTmdb)

  /** The clusters whose agreed take the last apply left pending ([[Take.Pending]]: a venue poster not
   *  hashed, an IMDb id not found in TMDB yet), with what it asked: the model's take is served meanwhile, typed Pending
   *  ([[StageWaits.outcomeOf]]). UK "Hocus Pocus", PL "Siostry (1972)" (drift slices): agreed, then after a restart pending on the
   *  posters of the candidates it read again, the model's no film served. */
  val takeWaits = scala.collection.concurrent.TrieMap.empty[String, ClusterWait]

  /** Forget the pending takes of every cluster but those `seen`. */
  def forgetAllBut(seen: collection.Set[String]): Unit = takeWaits --= takeWaits.keySet.toSet -- seen

  /** Why the film the families agree on in `verdict` is none of `listings`' ([[AgreedTake.pieceOf]]): a function of the
   *  two alone, which the pipeline keeps per model decision ([[DecisionCaches.pieceOf]]). */
  def pieceOf(verdict: StoredVerdict, listings: Seq[Listing]): Option[String] = agreed.pieceOf(verdict, listings)

  /** The film the first selected fill rule takes for a cluster the families agreed on nothing for, filed with their
   *  verdict ([[ClusterVerdicts]]): the fill take's rule ([[FillTake.filled]]). */
  def filled(decision: ResolverDecision): FillTake.Decide = fills.filled(decision)

  /** What `cluster` (its key, its sorted listings and their digest; `showing`, those whose poster speaks for its film),
   *  a model no-match, is taken as on the families' `verdict` — the decision as the model left it while there is none —
   *  with what taking it changes, as a value ([[AgreementTakes.Took]]): what its take asks — its posters, its finds —,
   *  the wait a take pending on them keeps, and whether a poster vetoed the agreed film. Changes nothing itself: its
   *  caller applies it ([[applied]]). Decided in rounds over the keys it reads ([[TakePosters.takeRounds]]): the venue
   *  posters' distances to the cluster's candidates and to the film the families agree on (the posters, the candidates,
   *  their records), TMDB's finds of the films' IMDb ids and the record the poster vote names. */
  def verdictTake(decision: ResolverDecision, cluster: AgreementEvidence.Cluster, showing: Seq[Listing], verdict: Option[StoredVerdict],
                  pieceOf: StoredVerdict => Option[String]): AgreementTakes.Took =
    // the posters vote once the families reached a verdict that takes no film: none agreed, or a poster vetoed it
    verdict.fold(AgreementTakes.Took(decision)) { v =>
      val piece = pieceOf(v)
      // what the take reads once however many rounds its parts take
      val once  = new AgreementTakes.Once
      candidates.takeRounds(cluster, showing) { (held, distances) =>
        val asking = mutable.Set.empty[Question]
        takeOfVerdict(AgreementTakes.Unagreed(decision, cluster.id, cluster.digest, cluster.listings, v, distances, held, once, asking), piece)
          .copy(asked = asking.toSet)
      }
    }

  /** `took`'s changes made for the cluster `id`: its wait kept (or none), what it asks and a poster's veto noted in
   *  `pass`; its decision. */
  def applied(id: String, took: AgreementTakes.Took, pass: AgreementPass): ResolverDecision = {
    took.waiting.fold(takeWaits -= id)(takeWaits(id) = _)
    pass.asked ++= took.asked
    if (took.vetoed) pass.posterVetoed += 1
    took.decision
  }

  /** The take of the families' verdict on `cluster` ([[verdictTake]]): the film they agree on, unless its billing names it
   *  as one piece beside another thing, a venue poster vetoes it, the venue's synopsis refuses it, or an answer it waits
   *  on is not in (pending); else the first of [[AgreementTakes.FallThrough]] to take one, and the line saying why none did. */
  private def takeOfVerdict(cluster: AgreementTakes.Unagreed, piece: Option[String]): AgreementTakes.Took =
    // a billing naming the agreed film as one piece decides before the agreed take is read, and reads nothing (UK "Kind
    // Hearts and Coronets - A Derek Webb Comedy play": read first, the agreed take asked its candidates' searches)
    piece.fold(agreedOrFell(cluster))(line => AgreementTakes.Took(taking(cluster.decision)(cluster.decision.basis, line)))

  /** The take of the film the families agree on for `cluster` ([[AgreedTake]]), else the first fall-through take's: the
   *  agreed take in rounds of its own, the rest reading on through what it read -- a key a later part reads decides no
   *  part before it again ([[HeldAnswers.apart]]). */
  private def agreedOrFell(cluster: AgreementTakes.Unagreed): AgreementTakes.Took = {
    import AgreementTakes.Took
    val AgreementTakes.Unagreed(decision, id, digest, listings, v, _, held, _, asking) = cluster
    val HeldAnswers.Apart(agreedTake, after) =
      held.apart(its => agreed.agreedTake(decision, id, digest, listings, v, its, asking, cluster.copy(held = its).distances))
    val rest = cluster.copy(held = after)
    agreedTake match {
      // a screen adaptation agreed for a listing naming a stage work ([[Agreement.agreed]]) yields to the relay its
      // screening days name: PL Kino Amok's bare "Manon" on the Met's broadcast day is the Met's, not Clouzot's
      case Take.Taken(agreed) if this.agreed.yieldsToBroadcast(listings) =>
        Took(ruleTake(AgreementTakes.BroadcastTake, rest).decided.getOrElse(agreed))
      case Take.Taken(agreed) => Took(agreed)
      case Take.Pending       => Took(decision, waiting = Some(ClusterWait(digest, asking.toSet)))
      case Take.Vetoed        => fellWaiting(rest).copy(vetoed = true)
      // the venue's synopsis naming a namesake's description says why, where nothing else takes one
      case Take.Refused(why)  =>
        val fell = fellWaiting(rest)
        if (fell.decision eq decision) fell.copy(decision = taking(decision)(decision.basis, why)) else fell
      // the guard that refused the film the families would agree on says why, where nothing else takes one
      case Take.Untaken       =>
        val fell = fellWaiting(rest)
        v.refused.filter(_ => fell.decision eq decision).fold(fell)(why => fell.copy(decision = taking(decision)(decision.basis, why)))
    }
  }

  /** The first of the fall-through takes to take a film for `cluster` ([[fellThrough]]) — and where none did while one of
   *  them waits on a question (a find, a poster, a broadcast's record), the cluster pending on it, as an agreed take is
   *  (PL "SEVENTEEN World Tour": filled by IMDb once TMDB's find of its id was filed, read as no film before it; the
   *  property "refine each take as answers are only filed"). */
  private def fellWaiting(cluster: AgreementTakes.Unagreed): AgreementTakes.Took = {
    val fell = fellThrough(cluster)
    AgreementTakes.Took(fell, waiting = Option.when((fell eq cluster.decision) && cluster.asking.nonEmpty)(ClusterWait(cluster.digest, cluster.asking.toSet)))
  }

  /** The takes a cluster the families' agreement took no film for is read by, by name — in [[AgreementTakes.FallThrough]]'s
   *  order, the first to take one deciding: each reads its own evidence and notes in the cluster's `asking` every question
   *  it waits on. */
  private[agreement] lazy val takes: Map[String, AgreementTakes.Unagreed => Option[ResolverDecision]] = Map(
    AgreementTakes.PosterVoteTake -> (u => posterVotes.voted(u.decision, u.distances(None), u.held)),
    AgreementTakes.BroadcastTake  -> (u => broadcasts.broadcast(u.decision, u.cluster, u.held, u.asking, u.once.bills)),
    AgreementTakes.FillTake       -> (u => fills.filledTake(u.decision, u.id, u.digest, u.listings, u.verdict, u.held, u.asking, u.distances)),
    AgreementTakes.CatalogueTake  -> (u => catalogues.catalogued(u.decision, u.listings, evidence.families.toSet, u.held, u.asking)))
  /** The take `rule` of `untaken`, decided in rounds of its own ([[HeldAnswers.apart]]), with what the take holds after. */
  private def ruleTake(rule: String, untaken: AgreementTakes.Unagreed): HeldAnswers.Apart[Option[ResolverDecision]] =
    untaken.held.apart(its => takes(rule)(untaken.copy(held = its)))
  /** The first of [[AgreementTakes.FallThrough]] to take a film for the cluster, else the cluster as the model left it:
   *  each read on through what those before it read. */
  @scala.annotation.tailrec
  private def fellThrough(untaken: AgreementTakes.Unagreed, rules: List[String] = AgreementTakes.FallThrough.toList): ResolverDecision =
    rules match {
      case Nil          => untaken.decision
      case rule :: rest =>
        val HeldAnswers.Apart(took, after) = ruleTake(rule, untaken)
        took match {
          case Some(decided) => decided
          case None          => fellThrough(untaken.copy(held = after), rest)
        }
    }
}

private[identity] object AgreementTakes {
  /** The takes a cluster the families agreed on no film for (or one a venue poster vetoed) is read by, IN ORDER: the
   *  first to take a film decides, and none after it is read (nor asks a question). The order is behaviour:
   *  - [[PosterVoteTake]]: the one candidate a venue poster matches within [[PosterEvidence.VoteBits]], none vetoing it;
   *  - [[BroadcastTake]]: the one record of the billed stage work broadcast on a screening day ([[agreement.Broadcast]]);
   *  - [[FillTake]]: the first selected unified fill rule's film ([[services.identity.agreement.UnifiedRules.filled]]), unless a venue
   *    poster vetoes it;
   *  - [[CatalogueTake]]: the film the listings' own catalogue ids name ([[agreement.Catalogue]]). Last though an exact id:
   *    where it names another film than a take above, the projection keeps that take, for the measure to list.
   *  A film the families agree on for a listing billing a stage work yields to [[BroadcastTake]] first (PL Kino Amok's bare
   *  "Manon" on the Met's broadcast day is the Met's, not Clouzot's). `identity-resolver.md` §21 lists this order; a spec
   *  holds the two together. */
  val PosterVoteTake = "poster-vote"
  val BroadcastTake  = "broadcast"
  val FillTake       = "fill"
  val CatalogueTake  = "catalogue"
  val FallThrough: Seq[String] = Seq(PosterVoteTake, BroadcastTake, FillTake, CatalogueTake)

  /** A model no-match the families' agreement took no film for, as the takes read it: its cluster id, listings and their
   *  digest, the families' verdict, its venue posters' distances to its candidates (and to `also`, each question they
   *  ask noted in the set given), what its take's round holds (`held`: [[TakePosters.takeRounds]]) and what the take
   *  reads once however many rounds its parts take (`once`); the questions it asks noted in `asking`. */
  private[agreement] final case class Unagreed(decision: ResolverDecision, id: String, digest: Long, listings: Seq[Listing], verdict: StoredVerdict,
                                   distancesNoting: Take.Noting, held: HeldAnswers, once: Once,
                                   asking: mutable.Set[Question] = mutable.Set.empty) {
    /** The cluster, as its candidates are read by ([[CorrectionKeySource.Candidates]]). */
    def cluster: AgreementEvidence.Cluster = AgreementEvidence.Cluster(id, listings, digest)
    /** Its venue posters' distances, the questions they ask noted in `asking`. */
    def distances: Distances = distancesNoting(held, _, asking)
  }

  /** What one take reads ONCE however many rounds its parts take ([[HeldAnswers.apart]]): each house production's title
   *  ([[AgreementCandidates.billedOnce]]). Made for one take, outside its rounds. */
  private[agreement] final class Once {
    lazy val bills: String => Boolean = AgreementCandidates.billedOnce()
  }
  /** A cluster's take, decided, with what taking it changes ([[AgreementTakes.applied]]): the questions it asks, the wait
   *  it keeps (`None`: none) and whether a venue poster vetoed the film the families agree on. */
  private[agreement] final case class Took(decision: ResolverDecision, waiting: Option[ClusterWait] = None, vetoed: Boolean = false,
                                           asked: Set[Question] = Set.empty)

  /** A cluster's venue posters' distances to its candidates and to the film given (an agreed or filled one): what a take
   *  is screened by ([[Take.screened]]). `Unknown` while a poster is not hashed. */
  private[agreement] type Distances = Option[Int] => Answer[Seq[Map[Int, Option[Int]]]]

  /** `d` taken on `basis`, `line` explaining it — with the `film`, `fallback` and `agreed` ids it takes, where they move. */
  private[agreement] def taking(d: ResolverDecision)(basis: ResolverDecision.Basis, line: String, film: Option[Int] = d.film,
                                          fallback: Option[ResolverDecision.Fallback] = d.fallback, agreed: Map[String, String] = d.agreed,
                                          rule: Option[String] = None): ResolverDecision =
    d.copy(film = film, basis = basis, explanation = d.explanation :+ line, fallback = fallback, agreed = agreed)(
      rule.fold(d.trace)(r => d.trace.copy(stage = Some(r))))

  /** A fallback film standing on `source`'s `id`: one standing on another database's id than IMDb's carries its `title`
   *  and `year`, that a link to its page is built of. */
  private[agreement] def fallbackOn(source: String, id: String, title: Option[String], year: Option[Int]): ResolverDecision.Fallback = {
    val notImdb = source != VoterFamily.Imdb.database
    ResolverDecision.Fallback(source, id, 1.0, title.filter(_ => notImdb), year.filter(_ => notImdb))
  }
}
