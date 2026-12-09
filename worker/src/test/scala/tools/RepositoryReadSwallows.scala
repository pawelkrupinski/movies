package tools

/**
 * The repository reads [[NoSwallowedFailureSpec]]'s shape 4 would flag — a `Try` around an awaited
 * Mongo read answered with something other than its failure — whose answer is right on its own
 * terms. Each says WHY. Keyed like the spec's own allowlist: (file, enclosing method, the `Try`
 * line trimmed). An entry whose site moved or went fails the spec's stale-entry check.
 */
object RepositoryReadSwallows {

  val Swallows: Map[(String, String, String), String] = Map(
    ("web/src/main/scala/controllers/MirrorFreshness.scala", "newestIn",
      "Try(Await.result(") ->
      "a dev /debug label's freshness stamp: None reads as 'freshness unknown', which is what a failed read is; logged",
    ("common/src/main/scala/tools/MongoIndex.scala", "uniqueNow",
      "Try(Await.result(database.getCollection[Document](collection).listIndexes().toFuture(), Timeout)).toOption.exists(_.exists { spec =>") ->
      "asked only after a conversion attempt failed, as 'did a sibling pod convert it meanwhile?': false retries the conversion, which is idempotent",
    ("common/src/main/scala/services/ServiceTags.scala", "load",
      "def load(c: MongoCollection[Document]): tools.TickRun = Try {") ->
      "a periodic refresh of an in-memory map: a failed read leaves every entry as it was and the next cycle retries; logged, and the run is TickRun.Incomplete",
    ("common/src/main/scala/services/UptimeSync.scala", "poll",
      "def poll(c: MongoCollection[Document]): tools.TickRun = Try {") ->
      "a periodic refresh of an in-memory map: a failed read leaves every entry as it was and the next cycle retries; logged, and the run is TickRun.Incomplete",
    ("worker/src/main/scala/services/resolution/ResolutionStore.scala", "removeForFilm",
      "Try {") ->
      "a forget: 0 entries forgotten is what a failed read-then-delete did; logged, and the next re-resolve asks the source again",
    ("web/src/main/scala/services/auth/MongoAuthExchangeCodeStore.scala", "remove",
      "Try(codes.take(code)).recover { case exception =>") ->
      "a single-use code whose take outcome is unknown: answered as unredeemable, the visitor signs in again; a retry could not be honoured safely anyway; logged at WARN",
    ("web/src/main/scala/services/users/UserRepository.scala", "revokeSessions",
      "Try(Option(Await.result(c.findOneAndUpdate(Filters.eq(\"id\", id.value), Updates.inc(\"sessionVersion\", 1),") ->
      "None is answered 503 'retry' by AuthController.revokeSessions — never read as 'no such user'",
    ("worker/src/main/scala/services/tasks/MongoChunkScrapeStore.scala", "startRun",
      "Try {") ->
      "None is 'did not claim the run': the scrape is not started twice, and the next tick tries again; logged"
  )
}
