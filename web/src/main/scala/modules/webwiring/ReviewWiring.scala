package modules.webwiring

import tools.DriverEquality.given

import java.nio.file.Paths

import controllers.{AgentJudgedCards, AgentJudgedController, AgentJudgedTakes, ReviewAnswerController, ReviewCardsPage, ReviewLabels, ReviewListingController, ReviewListingReads, ReviewQueueController, ReviewQueues, ReviewReads, TmdbPosterController}
import play.api.Mode
import services.review.{CachingReviewSource, InMemoryReviewAnswerStore, MongoReviewAnswerStore, MongoReviewSource, ReviewAnswers, ReviewSource, TmdbPosterLookup}

/** ── /debug/review ─────────────────────────────────────────────────────────
 *  The dev-only identity review pages. They read the LOCAL read-mirror and nothing else: with
 *  `MONGODB_MOVIES_MIRROR_URI` unset (or in prod) there are no sources, never a fall-back to the
 *  prod connection the rest of the app holds. Answers live on the same local instance, in
 *  `review_local.review_answers`. */
trait ReviewWiring { self: Wiring =>

  /** One client on the mirror for every country's review reads and the answer store; Dev only. */
  protected lazy val reviewMirrorClient: Option[org.mongodb.scala.MongoClient] =
    if environmentMode == Mode.Prod then None
    else processConfiguration.mirrorMongoUri.map(mirror => managedResources.register("review mirror client",
      tools.MongoClients.shared(settings.MongoMirror.clientSettings(mirror)))(_.close()))

  lazy val reviewSources: Map[models.Country, ReviewSource] =
    reviewMirrorClient.fold(Map.empty[models.Country, ReviewSource]) { client =>
      models.Country.all.map(c => c -> (new CachingReviewSource(
        new MongoReviewSource(client.getDatabase(_root_.settings.MongoMirror.databaseFor(c.mongoDb))), clock,
        ticker = com.github.benmanes.caffeine.cache.Ticker.systemTicker(),
        refreshOn = java.util.concurrent.ForkJoinPool.commonPool()): ReviewSource)).toMap
    }

  lazy val reviewAnswers: ReviewAnswers = new ReviewAnswers(reviewMirrorClient.fold(new InMemoryReviewAnswerStore: services.review.ReviewAnswerStore)(
    client => new MongoReviewAnswerStore(client.getDatabase(MongoReviewAnswerStore.Database))))

  private lazy val reviewLabelsPath = processConfiguration.reviewLabelsFile.map(_.value).getOrElse(Paths.get("REVIEW_LABELS_FILE-not-set"))

  // A candidate's TMDB poster (and an unnamed film's title) asked live when no stored read gives one; none without a TMDB key.
  private lazy val reviewTmdbPosters: Option[TmdbPosterLookup] =
    Option.when(environmentMode != Mode.Prod)(processConfiguration.tmdbApiKey.map(new TmdbPosterLookup(httpFetch, _))).flatten
  // Why the pages may be empty or answers not kept, for their banner (no mirror, answers in memory, no labels file).
  private lazy val reviewNotices: Seq[String] = (if reviewMirrorClient.isEmpty then
      Seq("MONGODB_MOVIES_MIRROR_URI is not set: these pages read only the local mirror (scripts/local-mirror/README.md), so they list nothing, and answers are kept in memory only.")
    else Nil) ++ (if processConfiguration.reviewLabelsFile.isEmpty then Seq(ReviewAnswerController.LabelsNotConfigured.capitalize) else Nil)
  private lazy val reviewReads  = new ReviewReads(reviewSources)
  private lazy val reviewListingReads = new ReviewListingReads(reviewReads)
  private lazy val reviewLabels = new ReviewLabels(reviewLabelsPath)
  private lazy val reviewCardsPage = new ReviewCardsPage(reviewAnswers, reviewReads, reviewNotices, urls = siteUrls)

  lazy val reviewQueueController: ReviewQueueController =
    new ReviewQueueController(controllerComponents, environmentMode, new ReviewQueues(reviewReads, reviewLabels, clock), reviewCardsPage)
  lazy val agentJudgedController: AgentJudgedController = new AgentJudgedController(controllerComponents, environmentMode,
    new AgentJudgedTakes(reviewAnswers, reviewLabels, agentJudgedCards), reviewReads, agentJudgedCards, reviewCardsPage, urls = siteUrls)
  private lazy val agentJudgedCards = new AgentJudgedCards(new controllers.TmdbFilmNames(reviewTmdbPosters))
  lazy val reviewListingController: ReviewListingController =
    new ReviewListingController(controllerComponents, environmentMode, reviewListingReads, reviewLabels, reviewNotices, urls = siteUrls)
  lazy val tmdbPosterController: TmdbPosterController = new TmdbPosterController(controllerComponents, environmentMode, reviewTmdbPosters)

  lazy val reviewAnswerController: ReviewAnswerController = new ReviewAnswerController(controllerComponents, environmentMode,
    reviewSources, reviewAnswers, reviewLabelsPath, clock, labels = if processConfiguration.reviewLabelsFile.isDefined then controllers.LabelsFile.Writable else controllers.LabelsFile.Unconfigured)

  /** The controllers the router serves the identity review routes with ([[modules.AppComponents.router]]). */
  lazy val reviewRouted = (reviewQueueController, agentJudgedController, reviewListingController, tmdbPosterController,
    reviewAnswerController)
}
