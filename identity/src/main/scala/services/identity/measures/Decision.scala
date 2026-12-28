package services.identity.measures

import models.{ListingKey, TmdbId}
import services.identity.vocabulary.{CandidateQuery, Question, ResolverEdge, RuleId}

/**
 * The resolver's verdict on one CLUSTER (`IdentityResolver`): which listings are one film, which
 * film that is (if any), how sure it is, and why.
 *
 *  - `film` is the TMDB id the cluster was matched to, `None` when no candidate was accepted —
 *    which is a verdict too ("a film the database does not know, or one the evidence cannot
 *    pick"), not a failure.
 *  - `confidence` is the probability, under the calibrated [[IdentityCalibration]], that the verdict
 *    is right: for a match, that `film` is the cluster's film and no rival is; for no match, that
 *    none of the candidates is.
 *  - `explanation` is the evidence it rests on, in order: each member's own best match, what
 *    joined the members, what was kept apart, and the lookups that could not be answered;
 *    `contradictions` the cannot-links that held a neighbour apart.
 *  - `fallback`, for no match, the film a fallback source holds that the cluster's evidence takes instead
 *    ([[Acceptance.fallback]]) — never a TMDB `film`.
 *  - `leaning`, for no match, the one TMDB film its members' own evidence leans to though no rule took it
 *    ([[Acceptance.leaning]]) — never a match, and no link on the card: the staging screen's and the take log's.
 *  - `unanswered`, how many of the cluster's candidate queries had no answer yet: a no-match with one is a gap, not a
 *    verdict on the film a card holds.
 *  - `candidate`, for no match, the best-ranked TMDB film its pooled evidence weighed and no member denies, with IMDb's
 *    number for it (0 when TMDB links none) — the film TMDB would have said, below every rule's cut: one more voter the
 *    agreement stage (`agreement.AgreementStage`) counts beside the other families, never a match on its own.
 *  - `agreed`, for a [[ResolverDecision.Basis.Agreed]] film, each agreeing family's own id of it (`"rt" -> "dune_2021"`):
 *    the signals the agreement rests on, kept with the decision as every other measure's evidence is.
 *  - `awaits`, for no film, the questions it is still waiting on -- its searches unanswered, the records its family's
 *    pools await, its listings' venue pages not read, the agreement's own questions: no film YET ([[outcome]]).
 *  - `filmTitled`, the members billed as a franchise's marathon whose node's own TMDB searches found a film of that very
 *    title ([[NonFilmEvents.filmTitled]]: "Skid Row Marathon", 2017): films, not the night their title reads
 *    as -- what the agreement stage reads of them, the model's own answers, never a search of its own.
 */
final case class ResolverDecision(members: Seq[ListingKey], film: Option[TmdbId], confidence: Double,
                                  basis: ResolverDecision.Basis, explanation: Seq[String],
                                  contradictions: Seq[String] = Nil, fallback: Option[ResolverDecision.Fallback] = None,
                                  leaning: Option[ResolverDecision.Leaning] = None,
                                  unanswered: Int = 0, agreed: Map[String, String] = Map.empty,
                                  candidate: Option[ResolverDecision.Leaning] = None, awaits: Set[Question] = Set.empty,
                                  filmTitled: Set[ListingKey] = Set.empty)(
                                  val trace: DecisionTrace = DecisionTrace.Empty) derives CanEqual {
  /** This decision with only what a stage after the model reads of its trace ([[DecisionTrace.kept]]). */
  def withTraceKept: ResolverDecision = copy()(DecisionTrace.kept(this))

  lazy val listings: Set[ListingKey] = members.toSet
  /** The first member: a decision decides at least one listing, and it is the one decisions are filed and ordered by. */
  def firstMember: ListingKey = members.headOption.getOrElse(throw new IllegalStateException("a resolver decision decides at least one listing"))
  /** The rule the first member whose node accepted the film alone accepted it by ([[DecidedBy]]'s fallback for a listing
   *  whose own node accepted none): the same for every member, so worked out once a decision, not once a listing — asked
   *  per listing it walked the members each time, 3% of a US order row's CPU (JFR, run 41302893834). */
  lazy val firstAccepted: Option[String] = members.iterator.flatMap(trace.nodes.get).flatMap(_.accepted).nextOption()
  /** What it comes to, typed: [[TakeOutcome.Pending]] while it awaits anything, naming what -- its film, if it took one,
   *  served all the same, but interim (P1) -- else a film taken (TMDB's or a fallback's), or no film ([[TakeOutcome.NoFilm]]). */
  def outcome: TakeOutcome =
    if awaits.nonEmpty then TakeOutcome.Pending(awaits)
    else served.map(TakeOutcome.Taken(_)).getOrElse(TakeOutcome.NoFilm(basis))
  /** The film it serves as `source:id`: its TMDB film (`tmdb:<id>`), else its fallback's, none when it took neither. */
  def served: Option[String] = film.map(id => s"tmdb:$id").orElse(fallback.map(f => s"${f.source}:${f.id}"))
  def tmdbId: Option[TmdbId]            = film
  /** The verdict in one line, as every screen and script names it: its film (for a no-match, the fallback's `source:id`
   *  it takes, if any), its confidence and its basis. */
  def headline: String =
    s"${film.fold(fallback.fold("no film")(f => s"${f.source}:${f.id}"))(id => s"tmdb $id")} (${ResolverDecision.percent(confidence)}, $basis)"
  /** The first `max` lines of `explanation` — the evidence the verdict rests on, most telling first — and, when some are
   *  left out, a last line saying how many: what a screen with no room for the whole of it shows. */
  def explanationShown(max: Int): Seq[String] =
    if explanation.size <= max then explanation else explanation.take(max) :+ s"… and ${explanation.size - max} more"
  def render: String = s"$headline — ${members.size} listing(s)\n    " + explanation.mkString("\n    ")
}

object ResolverDecision {

  /** How the verdict was reached. The unmatched bases say WHY no film was accepted. */
  enum Basis derives CanEqual {
    /** A curation pin named the film (confidence 1). */
    case Pinned
    /** At least one member's own evidence accepted the film. */
    case OwnMatch
    /** No member accepted a film alone; the cluster's POOLED evidence did (group-level voting). */
    case PooledMatch
    /** Unmatched: no candidate at all — every query answered, none named a film this evidence reaches. */
    case NoCandidate
    /** Unmatched: no candidate, and some of the cluster's queries could not be answered. */
    case NoEvidence
    /** Unmatched: the most likely candidate is denied by a member's own evidence (a cannot-link). */
    case Vetoed
    /** Unmatched: candidates were scored, and none reached the acceptance cut. */
    case BelowThreshold
    /** No TMDB rule took a film, but ≥3 other film database families each identified the same one
     *  (`agreement.AgreementStage`) — never decided by the model, only on the way to the projection. */
    case Agreed
    /** No TMDB rule took a film and no families agreed on one, but a venue poster matches one of the cluster's candidates
     *  alone (`PosterEvidence.vote`) — like [[Agreed]], only on the way to the projection. */
    case Poster
    /** No TMDB rule, family or poster took a film, but the cluster bills a stage work and screens on the day one record
     *  of it was broadcast (`agreement.Broadcast`) — like [[Agreed]], only on the way to the projection. */
    case Broadcast
    /** No TMDB rule, agreement, poster or broadcast took a film, but a FILL rule the signal selection chose
     *  (`UnifiedRules`, e.g. the one guard-passing film billed widely as a current release) did — like [[Agreed]], only on
     *  the way to the projection. */
    case Filled
    /** No TMDB rule, agreement, poster, broadcast or fill took a film, but a listing's own catalogue id — its venue's exact
     *  naming of it in another database (`CatalogueSources`) — maps to one its year and director do not contradict
     *  (`agreement.Catalogue`) — like [[Agreed]], only on the way to the projection. */
    case Catalogue
    /** The model took a film, but the evidence the stage reads against a model take (`agreement.Correction`) — the
     *  venues' Filmweb programmes, or the venue posters with the families — names another: the take is withdrawn and the
     *  cluster left without a film, the evidence in the explanation. Only on the way to the projection. */
    case Withdrawn
    /** The model took a film, but two kinds of evidence against it or more name the same other film
     *  (`agreement.Correction`): the cluster takes that one instead. Only on the way to the projection. */
    case Corrected
    /** Unmatched, and not a film at all: every listing of the cluster bills an event no film database holds — a concert,
     *  a class, a marathon, a secret screening, a series' episodes, a gaming session, a panto ([[NonFilmEvents]]) — so the agreement stage asked none of
     *  them about it. Like [[Agreed]], only on the way to the projection; its card is shown as any no-match's is. */
    case Event

    def matched: Boolean = this == Pinned || this == OwnMatch || this == PooledMatch || this == Agreed || this == Poster || this == Broadcast ||
      this == Filled || this == Catalogue || this == Corrected
  }

  def percent(p: Double): String = f"${p * 100}%.1f%%"

  /** A film of a fallback source a no-match takes: the source's name and its own id ("imdb", "tt0064570"; the agreement's
   *  "wikidata", "Q141180912" and "filmweb", "10105049"), the probability its evidence gave it, and the film's title and
   *  year as the source files them — what a link to a page keyed by both (Filmweb's) is built of. */
  final case class Fallback(source: String, id: String, probability: Double, title: Option[String] = None, year: Option[Int] = None) derives CanEqual
  /** The film a no-match leans to, and IMDb's title number for it ([[Film.imdbNumber]]). */
  final case class Leaning(film: TmdbId, imdbNumber: Int)
}

/** A resolve's result over a listing set. `violations` counts cannot-linked pairs inside one
 *  cluster (P3; zero by construction — a non-zero count is a solver bug). A resolve with an edge
 *  between two families never returns one: it throws `IdentityResolver.FamilyCrossing`. `queries`
 *  are the candidate queries in the order they were issued, `filmLookups` the films looked up,
 *  `films` what the decided films are. */
final case class Resolution(decisions: Seq[ResolverDecision], nodes: Int, familyOf: Map[ListingKey, Int],
                            edges: Seq[ResolverEdge], queries: Seq[CandidateQuery], filmLookups: Int,
                            unknownQueries: Int, unknownDetails: Int, unknownFilms: Int, violations: Int,
                            films: Map[TmdbId, Film],
                            /** How many listings — nodes alone, clusters pooled — the families scored
                             *  against their pools: the resolve's dominant cost. 0 where no family scored. */
                            scorings: Int = 0,
                            /** How many listing-film title relations the families read: once per pool film and
                             *  distinct titles a family bills, however many of its nodes and clusters bill them. */
                            titleRelations: Int = 0,
                            /** Each listing of a facts-free cluster whose title family backs two films or more by its
                             *  siblings' own statements, with those films and their venues ([[ClusterVoting.ownBacked]]):
                             *  what the population report counts as a contested bare listing. No take reads it. */
                            contested: Map[ListingKey, Map[TmdbId, Set[String]]] = Map.empty) {
  def families: Int = familyOf.values.toSet.size
  /** The partition over listing keys — what the order-independence properties compare. */
  lazy val partition: Set[Set[ListingKey]] = decisions.map(_.listings).toSet
  lazy val decisionOf: Map[ListingKey, ResolverDecision] = decisions.flatMap(d => d.members.map(_ -> d)).toMap
}

object Resolution {
  /** The identity model's resolution ([[IncrementalResolver.resolution]]): its `decisions` and the `films` they took, over
   *  its `nodes`, with no families, edges or lookups -- those are a whole resolve's. */
  def ofModel(decisions: Seq[ResolverDecision], nodes: Int, films: Map[TmdbId, Film]): Resolution =
    Resolution(decisions, nodes, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, films)
}

/** Which rules decided a [[ResolverDecision]], as rule ids — the structured twin of its explanation, for the
 *  identity trace (`identity_traces`): every listing's rules, and every rule's listings. Outside the decision's
 *  equality (its second parameter list): two decisions alike are alike however they were traced.
 *  @param pooled  the rule the cluster's POOLED scoring accepted its film by, if that decided it
 *  @param vetoed  why the cluster's best candidate was denied, and the member listing whose own evidence denied it
 *  @param nodes   each member listing's own rules: the rule its node accepted a film by alone, the kinds of
 *                 must-links joining it to the cluster, and the cannot-links holding a neighbour apart
 *  @param stage   the rule a stage after the model took (or withdrew) the film by, as one id — `fill:<rule>`,
 *                 `correction:<evidence>`, `withdrawal:<evidence>` ([[agreement.AgreementStage]]); none for the model's own */
final case class DecisionTrace(pooled: Option[String], vetoed: Option[DecisionTrace.Veto], nodes: Map[ListingKey, DecisionTrace.Node],
                               stage: Option[String] = None) derives CanEqual {
  /** `key`'s rule ids, by kind: `accept:`, `pooled:`, `veto:`, `join:`, `apart:`, and for a member no rule took alone,
   *  `refused:<rule>:<the first condition that stopped it>` for each rule. */
  def rulesOf(key: ListingKey): Seq[RuleId] = {
    val node = nodes.get(key)
    ((node.flatMap(_.accepted).map("accept:" + _) ++ pooled.map("pooled:" + _) ++ vetoed.map(v => "veto:" + DecisionTrace.id(v.reason)) ++
      node.toSeq.flatMap(_.joins.map("join:" + _)) ++ node.toSeq.flatMap(_.apart.map(reason => "apart:" + DecisionTrace.id(reason)))).map(RuleId(_)) ++
      node.toSeq.flatMap(_.refusals.map(_.ruleId))).toSeq.distinct
  }

  /** Did the model decide its members APART, as none of the film their cluster took ([[DecisionTrace.Apart]])? Then a
   *  rule its nodes accepted that film by alone was overruled by the model itself, and lends a stage after it nothing. */
  def decidedApart: Boolean = vetoed.exists(veto => veto.by.isEmpty && DecisionTrace.Apart(veto.reason))
}

object DecisionTrace {
  /** `measures`: the node's own measures against the film its decision took (or its best candidate when it took
   *  none) — the same map its scoring holds, rendered into weights only when a trace is written. `score`: the node's own
   *  probability of that film (`candidate`); `runnerUp`: the best other candidate it weighed, and its probability. */
  final case class Node(accepted: Option[String], joins: Seq[String], apart: Seq[String],
                        measures: Map[String, Measure] = Map.empty, candidate: Option[TmdbId] = None,
                        refusals: Seq[Refusal] = Nil, searched: Seq[String] = Nil, candidates: Seq[String] = Nil,
                        blocker: Option[String] = None, score: Option[Double] = None, runnerUp: Option[Rival] = None)
  /** A candidate a node weighed beside the one its trace is of: its TMDB id and the node's probability of it. */
  final case class Rival(film: TmdbId, score: Double)
  /** Why `rule` refused a node no rule took alone: the condition that stopped it (`why`, a fixed phrase), the
   *  candidate it was weighing then, and what that candidate's evidence said ("p 26.6% < 40.0%", the facts against
   *  it, the rival it lost to). `ruleId` is the indexed `refused:<rule>:<why>`. */
  final case class Refusal(rule: String, why: String, film: Option[TmdbId] = None, detail: String = "") {
    def ruleId: RuleId = RuleId(s"refused:$rule:${DecisionTrace.id(why)}")
  }
  final case class Veto(reason: String, by: Option[String])
  /** The vetoes of members the model decides apart, as none of their cluster's film (`ResolverRun`): billing several
   *  works, billing the film as one piece beside another thing, a namesake nothing of their own corroborates. */
  val BillsBoth: String      = "bills both works"
  val BilledAsPiece: String  = "billed as one piece"
  val Uncorroborated: String = "uncorroborated namesake"
  val Apart: Set[String]     = Set(BillsBoth, BilledAsPiece, Uncorroborated)
  val Empty: DecisionTrace = DecisionTrace(None, None, Map.empty)

  /** What of `decision`'s trace the model keeps with it, and stores: what a stage after the model reads of it
   *  ([[UnifiedEvidence]]'s `rule.*` signals and the guards they lift, read by the fill of a no-match) — of a no-match, the
   *  rule each member's node accepted its candidate by alone and the pooled rule; of a match, nothing. The whole trace goes
   *  to the trace store. Kept, so the stage reads what a whole resolve hands it (docs/design/identity-no-drift.md: the
   *  model kept no trace, so prod's fill never read a `rule.*` signal a whole resolve's did). Of members the model decided
   *  apart, nothing either: the rules their nodes accepted the film by are the model's own overruled ([[decidedApart]]). */
  def kept(decision: ResolverDecision): DecisionTrace =
    if decision.film.isDefined || decision.trace.decidedApart then Empty
    else {
      val nodes = decision.trace.nodes.collect { case (key, node) if node.accepted.isDefined => key -> Node(node.accepted, Nil, Nil, candidate = node.candidate) }
      if nodes.isEmpty && decision.trace.pooled.isEmpty then Empty else DecisionTrace(decision.trace.pooled, None, nodes)
    }

  /** A query as a trace shows it: `title "Manon (Ballet Live)"`, `director Polly Findlay`, `imdb "Manon"`. */
  def renderQuery(query: CandidateQuery): String = query match {
    case CandidateQuery.Title(text)    => s"title \"$text\""
    case CandidateQuery.Director(name) => s"director $name"
    case CandidateQuery.Imdb(title)    => s"imdb \"$title\""
    case CandidateQuery.ImdbTitled(t)  => s"imdb-titled \"$t\""
    case CandidateQuery.TitleCredit(t) => s"title-credit \"$t\""
  }
  /** A scored candidate as a trace shows it: `471328 2.4% rank 1 DENIED (…) 'BALLET LIVE. MANON. ROYAL ÓPERA HOUSE'`. */
  private[identity] def renderCandidate(scored: Scored): String =
    s"${scored.candidate.tmdbId} ${ResolverDecision.percent(scored.probability)} rank ${scored.rank.fold("-")(_.toString)}" +
      s"${scored.denial.fold("")(why => s" DENIED ($why)")} ${scored.candidate.film.titled}"

  /** What stopped a node no rule took alone, as one id the next investigation can be ranked by: its searches found
   *  no candidate (`search:found-nothing`, or `search:unanswered` when a lookup went unanswered), every candidate
   *  was vetoed (`veto:<the best one's veto>`), or one stood and no rule took it (`rule:<why the calibrated rule
   *  refused it>` — below the cut, a runner-up its facts do not beat, a closer record). */
  private[identity] def blockerOf(own: Seq[Scored], unanswered: Boolean, refusals: Seq[Refusal]): String =
    if own.isEmpty then if unanswered then "search:unanswered" else "search:found-nothing"
    else if own.forall(scored => scored.denied || scored.suggestedOnly) then
      s"veto:${id(own.flatMap(_.denial).headOption.fold("imdb-suggested only")(_.why))}"
    else refusals.find(_.rule == "favoured-calibrated").orElse(refusals.headOption).fold("rule:none")(refusal => s"rule:${id(refusal.why)}")
  /** A reason as a rule id: "Learned(runtime.delta >= 11 AND title in {none,overlap})" → "learned-runtime-delta-11-and-title-in-none-overlap".
   *  An upper bound keeps its sense ("runtime.delta <= -7" → "runtime-delta-at-most-minus-7"): the signed runtime learns a
   *  rule on each side of 0, and "<= -1" and ">= 1" must stay two ids. */
  def id(reason: String): String = reason.toLowerCase(java.util.Locale.ROOT).replace("<= -", " at-most minus ").replace("<=", " at-most ")
    .replaceAll("[^\\p{L}\\p{N}]+", "-").stripPrefix("-").stripSuffix("-")
}

/** A decision's outcome, typed (docs: identity-flips-structural-2026-10-30): a film taken, no film -- nothing pending, a
 *  verdict -- or no film YET, the questions it awaits named. What the flip check and the equivalence properties read,
 *  never the explanation's prose. */
enum TakeOutcome {
  case Taken(film: String)
  case NoFilm(basis: ResolverDecision.Basis)
  case Pending(awaits: Set[Question])

  /** Is it still waiting on something? */
  def isPending: Boolean = this match {
    case Pending(_) => true
    case _          => false
  }
}
