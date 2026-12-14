package tools

import services.identity._

import java.time.Clock
import scala.annotation.nowarn
import scala.jdk.CollectionConverters._
import scala.util.Try

/** The agreement's catalogue questions answered as the worker answers them — the ids mapped by Wikidata (a Letterboxd
 *  slug on no item by its own page), the venue pages' links read — through `fetch` (the experiment's cache, else live,
 *  kept: [[ExperimentCacheFetch]]), and filed among `families`' answers, where the unmatched-cluster fixtures record them.
 *  For the measures and the fixture tools only. */
@nowarn("msg=unused import")
final class CatalogueFill(families: CatalogueFill.Families, clock: Clock, fetch: HttpFetch) {
  import services.identity.vocabulary.*
  import services.identity.measures.*
  // The identity adapters, in either package a ref keeps them (OlderRefsPackage: services.identity.adapters before
  // 2026-11-18, services.identityadapters since).
  import services.identity.adapters.*, services.identityadapters.*, services.tmdb.*, services.agreementasks.*, services.identitystaging.*, services.lookupfill.*, services.identityvenuepages.*, services.identityprojection.*, services.identitymodel.*

  val answers: CatalogueAnswerStore = new CatalogueAnswerStore(families, clock, UnmatchedClusters.CataloguePages)
  private val mapping = new WikidataCatalogueMapping(new services.enrichment.WikidataClient(fetch), new services.enrichment.LetterboxdClient(fetch))
  private val pages   = new CatalogueLinkReader(UnmatchedClusters.CataloguePages.map(_ -> fetch))

  /** How often each question's ask failed, toward [[unreachable]]. */
  private val failures = new java.util.concurrent.ConcurrentHashMap[CatalogueQuestion, Integer]()

  /** The questions given up on: asked [[AgreementQuestionRounds.Attempts]] times, never answered -- a page its host refuses
   *  on every ask (a retired listings site's 403: Identity capture #24), as the family questions' rounds give one up. */
  def unreachable: Set[CatalogueQuestion] =
    failures.asScala.collect { case (question, n) if n >= AgreementQuestionRounds.Attempts => question }.toSet

  /** Asks and files `questions`, those given up on aside: ids a batch of one source at a time, pages four at a time. A
   *  question whose ask fails stays a gap, said so, and counts toward [[unreachable]]. */
  def file(questions: Iterable[CatalogueQuestion]): Unit = {
    val givenUp = unreachable
    failedOf(questions.filterNot(givenUp)).foreach(failures.merge(_, 1, (a, b) => a + b))
  }

  /** [[file]], returning the questions whose ask failed: each a failed ask, as the worker's memory records one
   *  (`QuestionMemory.failed`), for a replay that tells a failed question from one never asked ([[scripts.StageAnswers]]). */
  def failedOf(questions: Iterable[CatalogueQuestion]): Seq[CatalogueQuestion] = {
    val (ids, read) = questions.toSeq.partition(_.isInstanceOf[CatalogueQuestion.Id])
    val failed      = java.util.concurrent.ConcurrentLinkedQueue[CatalogueQuestion]()
    def fileBatch(batch: Seq[CatalogueQuestion], kind: String): Unit =
      Try(AgreementCatalogueQuestions.file(answers, mapping, pages, batch)).failed.foreach { e =>
        println(s"catalogue $kind: $e"); batch.foreach(failed.add)
      }
    ids.groupBy { case CatalogueQuestion.Id(id) => id.source; case _ => "" }.values.flatMap(_.grouped(AgreementCatalogueQuestions.Batch))
      .foreach(fileBatch(_, "ids"))
    tools.ConcurrentAsks.each(read, atOnce = 4)(page => fileBatch(Seq(page), "page"))
    failed.asScala.toSeq
  }
}

@nowarn("msg=unused import")
object CatalogueFill {
  import services.identity.vocabulary.*
  import services.identity.measures.*
  // The identity adapters, in either package a ref keeps them (OlderRefsPackage: services.identity.adapters before
  // 2026-11-18, services.identityadapters since).
  import services.identity.adapters.*, services.identityadapters.*, services.tmdb.*, services.agreementasks.*, services.identitystaging.*, services.lookupfill.*, services.identityvenuepages.*, services.identityprojection.*, services.identitymodel.*

  type Families = FamilyAnswerStore
}
