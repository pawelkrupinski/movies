package controllers

import java.time.Instant

import scala.concurrent.{ExecutionContext, Future}
import scala.util.{Failure, Success, Try}

import models.Country
import services.identity.measures.ResolverDecision
import services.review.{DigestItem, LabelRow, ReviewAnswers, ReviewCard, ReviewCards, ReviewCluster, ReviewClusterId, ReviewDigest, ReviewSource, DecisionScope}

/**
 * What the dev-only review pages read, country by country: each country's [[ReviewSource]] over the LOCAL read-mirror
 * (`sources`, built by the wiring from `MONGODB_MOVIES_MIRROR_URI` alone; none without a mirror), its clusters and the
 * cards of the clusters on screen; one listing's or cluster's own reads are [[ReviewListingReads]]'. The countries are read side by side, so a page over every country waits on its
 * slowest, not on their sum; a country whose read failed is reported, never shown as one with no clusters.
 */
final class ReviewReads(sources: Map[Country, ReviewSource]) {

  /** Whether a mirror holds `country`. */
  def holds(country: Country): Boolean = sources.contains(country)

  /** The countries `code` selects that a mirror holds: every one of them for none or `all`. */
  def countriesOf(code: Option[String]): Seq[Country] =
    code.filterNot(_ == "all").flatMap(Country.byCode).fold(Country.all.filter(holds))(c => Seq(c).filter(holds))

  def sourceOf(country: Country): ReviewSource = sources.getOrElse(country, ReviewSource.empty)

  /** `read` of each country, side by side: a page over every country waits on its slowest, not on their sum, and no
   *  thread waits on any of them. Each read bounds its own Mongo calls; one that fails is that country's `Failure`. */
  def perCountry[A](countries: Seq[Country])(read: Country => Future[A]): Future[Seq[(Country, Try[A])]] = {
    given ExecutionContext = ExecutionContext.parasitic
    Future.sequence(countries.map(c => Future.delegate(read(c)).transform(answer => Success(c -> answer))))
  }

  /** Each country's `Seq` read, the failed ones reported rather than shown as none. */
  def reported[A](read: Seq[(Country, Try[Seq[A]])]): (Seq[A], Seq[String]) =
    (read.collect { case (_, Success(cs)) => cs }.flatten,
      read.collect { case (c, Failure(e)) => s"${c.code}: could not read identity_model_families (${e.getMessage})" })

  // The clusters of each decisions read, kept as long as the read is: a source that keeps its reads answers the same
  // one until it reads again, so its clusters, their ids and member keys are worked out once. Weak keys compare by
  // identity; an empty read (`Nil`, shared) is no clusters whichever country it came from.
  private val clustersKept = tools.BoundedCache.ofSize(16).weakKeys().build[Seq[ResolverDecision], Seq[ReviewCluster]]()

  /** Each selected country's clusters, a failed read reported rather than shown as no clusters. */
  def clustersOf(countries: Seq[Country], scope: DecisionScope): Future[(Seq[ReviewCluster], Seq[String])] =
    chosenOf(countries, scope)(_ => Future.successful)

  /** What `choose` picks of each selected country's clusters, each country's read on its own thread; a failed read
   *  reported rather than shown as no clusters. */
  def chosenOf[A](countries: Seq[Country], scope: DecisionScope)
                 (choose: Country => Seq[ReviewCluster] => Future[Seq[A]]): Future[(Seq[A], Seq[String])] = {
    given ExecutionContext = ExecutionContext.parasitic
    perCountry(countries)(c => ReviewSource.offThread(clustersKept.get(sources(c).decisions(scope), _.map(ReviewCluster.of(c, _))))
      .flatMap(choose(c))).map(reported)
  }

  /** Each Agent-judged item's cluster, in the items' order, each country's read on its own thread; a failed read
   *  reported rather than shown as no clusters. */
  def clustersOf(items: Seq[DigestItem]): Future[(Seq[(ReviewCluster, DigestItem)], Seq[String])] = {
    val byCountry = items.groupBy(_.country)
    val order     = items.map(_.id).zipWithIndex.toMap
    perCountry(byCountry.keys.toSeq.flatMap(Country.byCode))(c => ReviewSource.offThread {
      val decisions = sourceOf(c).allDecisions()
      byCountry(c.code).map(i => ReviewDigest.clusterOf(c, i, decisions) -> i)
    }).map { read =>
      val (clusters, errors) = reported(read)
      (clusters.sortBy { case (_, i) => order(i.id) }, errors)
    }(using ExecutionContext.parasitic)
  }

  /** The cluster `id` of `country`'s decisions: none when it is not there, the failure when they could not be read. */
  def cluster(country: Country, id: ReviewClusterId): Try[Option[ReviewCluster]] =
    Try(sourceOf(country).allDecisions()).map(_.iterator.map(ReviewCluster.of(country, _)).find(_.id == id))

  /** The cards of `shown`, each country's built from its own source's reads; a failed one fails the page. */
  def cards(shown: Seq[(ReviewCluster, Option[Instant])], labels: Seq[LabelRow], index: ReviewAnswers.Index): Future[Seq[ReviewCard]] = {
    given ExecutionContext = ExecutionContext.parasitic
    val byCountry = shown.groupBy(_._1.country)
    Future.sequence(byCountry.keys.toSeq.map(c => ReviewCards.build(sourceOf(c), byCountry(c), labels, index))).map(_.flatten)
  }
}
