package controllers

/** This application's reverse routes, built on its own mount path (`play.http.context`). Use these, never the generated
 *  `controllers.routes.*`: those read `router.RoutesPrefix`, one value for the whole JVM, overwritten by every router
 *  booted. Each member is Play's own reverse controller, handed the prefix; Scala takes this as an ordinary parameter, `urls`, and gives it only to the templates it
 *  renders, which take it as their implicit `urls`.
 */
final class SiteUrls(mountPath: String) {
  val AgentJudgedController      = new ReverseAgentJudgedController(mountPath)
  val Assets                     = new ReverseAssets(mountPath)
  val CadenceController          = new ReverseCadenceController(mountPath)
  val DebugController            = new ReverseDebugController(mountPath)
  val DebugReadModelController   = new ReverseDebugReadModelController(mountPath)
  val DebugStreamController      = new ReverseDebugStreamController(mountPath)
  val EnvConfigController        = new ReverseEnvConfigController(mountPath)
  val FacebookDataDeletionController = new ReverseFacebookDataDeletionController(mountPath)
  val IdentityStagingController  = new ReverseIdentityStagingController(mountPath)
  val LandingController          = new ReverseLandingController(mountPath)
  val LegalController            = new ReverseLegalController(mountPath)
  val MovieController            = new ReverseMovieController(mountPath)
  val OauthSignInController      = new ReverseOauthSignInController(mountPath)
  val PickerController           = new ReversePickerController(mountPath)
  val ReviewListingController    = new ReverseReviewListingController(mountPath)
  val ReviewQueueController      = new ReverseReviewQueueController(mountPath)
  val ShareCardGalleryController = new ReverseShareCardGalleryController(mountPath)
  val SsoController              = new ReverseSsoController(mountPath)
  val TaskRunController          = new ReverseTaskRunController(mountPath)
  val TasksController            = new ReverseTasksController(mountPath)
  val TmdbPosterController       = new ReverseTmdbPosterController(mountPath)
  val TuneController             = new ReverseTuneController(mountPath)
  val UptimeStreamController     = new ReverseUptimeStreamController(mountPath)
}
