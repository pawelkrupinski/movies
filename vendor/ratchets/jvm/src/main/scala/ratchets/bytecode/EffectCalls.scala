package ratchets.bytecode

import ratchets.config.Knowledge

/** WHAT COUNTS AS IO for the effect measures ([[MixedEffects]]): the calls on a handle to the world the caller was
  * handed, the calls that hand a task to another thread, and the [[Judge]] that tells a call performs IO for one
  * repository's profiles.
  */
object EffectCalls {

  def any(prefixes: Seq[String])(call: String): Boolean = prefixes.exists(p => call == p || call.startsWith(p))

  /** Calls on a handle to the world that the caller was handed: the clock, randomness, a process, an executor. */
  val HandleCalls: Seq[String] = Seq(
    "java.time.Clock#",
    "java.time.InstantSource#",
    "java.time.Instant#now",
    "java.util.Random#next",
    "scala.util.Random#next",
    "java.lang.Process#",
    "java.util.concurrent.ExecutorService#",
    "java.util.concurrent.ScheduledExecutorService#",
    "java.util.concurrent.Executor#"
  )

  /** The calls that hand a task (a lambda, a Runnable, a by-name body) to another thread or queue: an executor's
    * `execute`, `submit`, `invoke*` and `schedule*`, `CompletableFuture`'s `*Async` starters, a
    * `scala.concurrent.Future { ... }`. They run nothing themselves: the TASK's body is the effect, charged where the
    * lambda is defined.
    */
  val HandOvers: Seq[String] = Seq(
    "java.util.concurrent.Executor#execute",
    "java.util.concurrent.ExecutorService#submit",
    "java.util.concurrent.ExecutorService#invoke",
    "java.util.concurrent.ScheduledExecutorService#schedule",
    "java.util.concurrent.CompletableFuture#supplyAsync",
    "java.util.concurrent.CompletableFuture#runAsync",
    "scala.concurrent.Future$#apply"
  )

  /** What counts as IO for one repository: the calls the [[Knowledge]] of its profiles name, and the JDK's handles. */
  final class Judge(val knowledge: Knowledge) {

    /** Every IO call but the drivers': the `effect-call` rows but logging and metrics, the handles' and the vendor SDKs'
      * (`client-call`).
      */
    private val ioCalls: Seq[String] =
      knowledge.effectCalls
        .filterNot(c => (knowledge.logCalls ++ knowledge.driverOwners).exists(l => c.startsWith(l) || l.startsWith(c))) ++
        HandleCalls ++ knowledge.clientCalls

    /** Whether a call performs IO: a direct touch of the clock, a process or the environment ([[touchOf]]) always does. */
    def isIo(call: String): Boolean =
      !any(knowledge.logCalls)(call) && !any(HandOvers)(call) &&
        (any(ioCalls)(call) || knowledge.isDriverRun(call) || touchOf(call).nonEmpty)

    /** A dynamic statement's run (a `dynamic-run` row): IO the sites do not see yet (making it a site is a re-measure of
      * every effect measure). It counts only where an adapter method is asked whether it does IO of its own besides the
      * clock (`stamping`): a repository method's query window read the clock as its callers' second read (lane r-rd,
      * 2026-12-17).
      */
    def runsDynamicQuery(call: String): Boolean = knowledge.dynamicRuns.exists(call.startsWith)

    /** Which of the three a direct call touches, if any. */
    def touchOf(call: String): Option[String] =
      if (
        call == "java.lang.System#currentTimeMillis" || call.startsWith("java.time.Clock#system") ||
        call.startsWith("java.time.") && call.endsWith("#now()")
      ) Some("clock")
      else if (
        call.startsWith("java.lang.ProcessBuilder#") || call.startsWith("java.lang.Runtime#exec") ||
        call.startsWith("scala.sys.process.")
      ) Some("process")
      else if (
        (Seq(
          "java.lang.System#getenv",
          "java.lang.System#getProperty",
          "java.lang.System#getProperties",
          "scala.sys.package$#env",
          "scala.sys.package$#props",
          "scala.util.Properties$#env",
          "scala.util.Properties$#prop") ++ knowledge.environmentTouches).exists(call.startsWith)
      ) Some("environment")
      else None
  }
}
