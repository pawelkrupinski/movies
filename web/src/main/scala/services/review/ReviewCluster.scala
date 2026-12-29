package services.review

import java.time.Instant

import models.{Country, TmdbId}
import models.ListingKey
import services.identity.measures.ResolverDecision

/** Whether the stored decision vetoed a candidate film. */
enum CandidateStanding derives CanEqual { case Weighed, Vetoed }

/** Whether a cluster's stored decision answered from its own record or fell back to another database's. */
enum ClusterAnswer derives CanEqual { case Own, FromFallback }

/** A film the resolver weighed for a cluster: its probability where the explanation states one, and
 *  whether a member's own evidence denied it (and why). */
final case class ReviewCandidate(film: TmdbId, probability: Option[Double], standing: CandidateStanding = CandidateStanding.Weighed,
                                 denial: Option[String] = None) {
  def vetoed: Boolean = standing == CandidateStanding.Vetoed
  def survives: Boolean = !vetoed && denial.isEmpty
}

/**
 * One cluster of the identity model (`identity_model_families.decisions[]`) as the review pages read it.
 * `candidates` are the films the decision names, best first: the best rejected or vetoed candidate of
 * its pooled scoring, the members' own matches and their pooled vote, and the `candidate` / `leaning` it stored.
 */
final case class ReviewCluster(country: Country, members: Seq[ListingKey], film: Option[TmdbId], confidence: Double,
                               basis: ResolverDecision.Basis, explanation: Seq[String], answer: ClusterAnswer,
                               candidates: Seq[ReviewCandidate], reasons: ReviewReasons = ReviewReasons(),
                               // an answer's key when it is not the members' own: the Agent-judged tab answers one listing AND film
                               answerKey: Option[ReviewClusterId] = None) {
  lazy val reviewMembers: Seq[ReviewMember] = members.map(ReviewMember.of)
  lazy val id: ReviewClusterId = answerKey.getOrElse(ReviewClusterId.of(reviewMembers))
  /** The members as `movie_slots.listingKey` writes them ([[ListingKey.serialised]]). */
  lazy val memberKeys: Seq[String] = members.map(ListingKey.serialised)
  def title: String = members.headOption.fold("")(_.rawTitle)
  /** The best candidate the resolver weighed, vetoed or not: what the queue and the matchable page sort by. */
  def best: Option[ReviewCandidate] = candidates.headOption

  /** The films the model weighed, in its order. */
  def candidateFilms: Seq[TmdbId] = candidates.map(_.film)
  /** The best candidate's probability, 0 when none is stated. */
  def bestProbability: Double = best.flatMap(_.probability).getOrElse(0.0)
  def unmatched: Boolean = film.isEmpty && answer == ClusterAnswer.Own
  /** The best candidate no veto denied — never a vetoed film, which the resolver does not suggest. */
  def lead: Option[ReviewCandidate] = candidates.find(_.survives)
  /** The candidates a member's own evidence denied, best first. */
  def vetoedCandidates: Seq[ReviewCandidate] = candidates.filterNot(_.survives)
  /** The film the card puts forward: the match, else the best candidate that survived its vetoes. */
  def shown: Option[TmdbId] = film.orElse(lead.map(_.film))
  /** With `films` — what prod serves its listings as — among its candidates, after those the resolver weighed. */
  def withCandidates(films: Seq[TmdbId]): ReviewCluster =
    copy(candidates = (candidates ++ films.filterNot(film.contains).map(ReviewCandidate(_, None))).distinctBy(_.film))
}

object ReviewCluster {
  // ResolverDecisions writes: "best vetoed candidate 1703622 at 62.5%, denied: <why>, (<measures>)"
  //                       and "best rejected candidate 677558 at 86.4% (<measures>)"
  private val Best = """best (vetoed|rejected) candidate (\d+) at ([\d.]+)%(?:, denied: (.*?),)? \(""".r.unanchored
  private val Own    = """own match (\d+) at ([\d.]+)%""".r.unanchored
  // "pooled evidence of 3 node(s) → 677558 at 86.4%"
  private val Pooled = """pooled evidence of \d+ node\(s\) → (\d+) at ([\d.]+)%""".r.unanchored
  private def fraction(pct: String): Option[Double] = pct.toDoubleOption.map(p => (BigDecimal(p) / 100).toDouble)

  def of(country: Country, decision: ResolverDecision): ReviewCluster = {
    // Every group of `Best`, `Own` and `Pooled` bar `Best`'s denial is mandatory in its pattern, never null.
    val best = decision.explanation.collectFirst { case Best(kind, film, pct, denial) =>
      ReviewCandidate(TmdbId(film.nn.toInt), fraction(pct.nn), if kind.nn == "vetoed" then CandidateStanding.Vetoed else CandidateStanding.Weighed, Option(denial)) }
    val own = decision.explanation.collect {
      case Own(film, pct)    => ReviewCandidate(TmdbId(film.nn.toInt), fraction(pct.nn))
      case Pooled(film, pct) => ReviewCandidate(TmdbId(film.nn.toInt), fraction(pct.nn))
    }
    val stored = (decision.candidate.toSeq ++ decision.leaning.toSeq).map(lean => ReviewCandidate(lean.film, None))
    val candidates = (best.toSeq ++ own.sortBy(-_.probability.getOrElse(0.0)) ++ stored)
      .filterNot(c => decision.film.contains(c.film)).distinctBy(_.film)
    ReviewCluster(country, decision.members, decision.film, decision.confidence, decision.basis, decision.explanation,
      if decision.fallback.isDefined then ClusterAnswer.FromFallback else ClusterAnswer.Own, candidates, ReviewReasons.of(decision))
  }
}

/** Which clusters each review page lists, and in what order. Pure: the pages and their tests share it. */
object ReviewSelection {

  /** Every unmatched cluster, and each matched one the resolver is unsure of — a pooled take, or one prod serves a
   *  listing of otherwise than it was decided — those an answer settles the most listings of first
   *  ([[ReviewPriority.score]]: listings no label settles yet × the probability the resolver is wrong on them), then
   *  the most such listings, then by title. */
  def queue(clusters: Seq[ReviewCluster], served: Map[String, Option[TmdbId]], judged: JudgedListings): Seq[(ReviewCluster, ReviewPriority)] =
    clusters.map(c => c -> ReviewPriority.of(c, served, judged)).map { case (c, p) => c.withCandidates(p.served.flatten) -> p }
      .filter { case (c, p) => c.unmatched || p.stagesDisagree || (c.film.isDefined && c.basis == ResolverDecision.Basis.PooledMatch) }
      .sortBy { case (c, p) => (-p.score, -p.listings, c.title) }

  /** Unmatched clusters whose best candidate the resolver itself rated at `min` or more — held back
   *  below the line (BelowThreshold), or vetoed by a guard (Vetoed) — optionally of one basis. */
  def matchable(clusters: Seq[ReviewCluster], min: Double, basis: Option[ResolverDecision.Basis]): Seq[ReviewCluster] =
    clusters.filter(c => c.unmatched && c.best.exists(_.probability.exists(_ >= min)) && basis.forall(_ == c.basis))
      .sortBy(c => (-c.bestProbability, c.title))

  /** How many clusters each basis would list at `min`. */
  def matchableByBasis(clusters: Seq[ReviewCluster], min: Double): Seq[(ResolverDecision.Basis, Int)] =
    matchable(clusters, min, None).groupBy(_.basis).view.mapValues(_.size).toSeq.sortBy(-_._2)

  /** Matched clusters a listing of which was (re)written since `since`, least confident first. The model
   *  stores no decision time: a member's `movie_slots.updatedAt` stands in for it. */
  def recent(clusters: Seq[ReviewCluster], updatedAt: Map[String, Instant], since: Instant): Seq[(ReviewCluster, Instant)] =
    byConfidence(clusters.filter(_.film.isDefined).flatMap { c =>
      c.memberKeys.flatMap(updatedAt.get).maxOption.filterNot(_.isBefore(since)).map(c -> _)
    })

  /** Least confident first, the latest first among equals — the order [[recent]] lists in, kept when several lists merge. */
  def byConfidence(chosen: Seq[(ReviewCluster, Instant)]): Seq[(ReviewCluster, Instant)] =
    chosen.sortBy { case (c, at) => (c.confidence, -at.toEpochMilli) }
}
