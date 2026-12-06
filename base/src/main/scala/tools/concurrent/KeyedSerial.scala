package tools.concurrent

import java.util.concurrent.{CompletableFuture, CompletionException, ConcurrentHashMap, Executor}

import scala.util.control.NonFatal

/** A single-writer chain per key, no lock anywhere: a job on one key runs after every job queued before it on that key, jobs on
 *  different keys proceed side by side, a job on several keys waits for all of them and runs alone on each. Each key holds the
 *  TAIL of its chain (a future); a job links itself on as the new tail of its keys, and runs on `executor` (virtual threads, for work that does IO) once the tails it
 *  replaced have completed -- so no lock is held while a job runs and a job may do IO. A job's failure comes back through its
 *  own future and never stalls the chain. A key's entry goes when its chain goes idle, so the map holds only keys in flight.
 *
 *  Why linking goes through one [[SerialRunner]]: two multi-key jobs linking key by key could meet in opposite orders on two
 *  keys (A before B on one, B before A on the other) and wait on each other for ever. One writer links them one at a time, so
 *  every key sees the jobs in the same order and waits only point backwards: no cycle. Linking is IO-free and a few map writes.
 *
 *  Reentrant by an explicit value, never by the thread: each job's task is handed the keys it holds ([[KeyedSerial.Held]]),
 *  and a job that submits work passing them on runs that work at once, inline, when its keys are among them. An entry
 *  point holds nothing ([[KeyedSerial.Held.none]], the default); a nested call that forgot to pass its `Held` on would
 *  wait on its own job, so every nesting caller passes it. */
final class KeyedSerial[K](executor: Executor) {
  private val tails   = new ConcurrentHashMap[K, CompletableFuture[Unit]]
  private val linking = new SerialRunner

  /** `task` after every job queued before it on each of `keys`, handed the keys it then holds (with `held`'s); its result,
   *  or its failure, comes through the future. Run at once, inline, when `held` already holds every one of `keys`. */
  def submit[A](keys: Iterable[K], held: KeyedSerial.Held[K] = KeyedSerial.Held.none[K])(task: KeyedSerial.Held[K] => A): CompletableFuture[A] = {
    val own = keys.toSet
    if (own.subsetOf(held.keys)) CompletableFuture.completedFuture(held).thenApply(task(_))
    else {
      val result = new CompletableFuture[A]
      val done   = new CompletableFuture[Unit]
      val before = linking.run(own.toSeq.flatMap(key => Option(tails.put(key, done))))
      // Outside the linking step: an executor that runs a job on the calling thread must not hold the one writer meanwhile.
      CompletableFuture.allOf(before*).whenCompleteAsync((_, _) => execute(own, result, done)(task(KeyedSerial.Held(held.keys ++ own))), executor)
      result
    }
  }

  /** [[submit]] and wait for the result (a failure is rethrown here). */
  def run[A](keys: Iterable[K], held: KeyedSerial.Held[K] = KeyedSerial.Held.none[K])(task: KeyedSerial.Held[K] => A): A =
    try submit(keys, held)(task).join()
    catch { case e: CompletionException => throw e.getCause }

  /** Keys with a chain in flight: empty once every job has finished. */
  def inFlight: Int = tails.size

  /** Runs `task`, then clears its keys' entries (before anyone is told, so a caller woken by `result` sees a map without them). */
  private def execute[A](own: Set[K], result: CompletableFuture[A], done: CompletableFuture[Unit])(task: => A): Unit = {
    val outcome = try Right(task) catch { case NonFatal(e) => Left(e) }
    own.foreach(tails.remove(_, done))
    done.complete(())
    outcome.fold(result.completeExceptionally, result.complete)
    ()
  }
}

object KeyedSerial {
  /** The keys a running job holds, handed to its task: the token a nested submit passes on to run inline on them. */
  final case class Held[K] private[concurrent] (keys: Set[K])
  object Held {
    /** What an entry point holds: no key. */
    def none[K]: Held[K] = Held(Set.empty)
  }

  /** Jobs run on the thread that frees them: no pool, so a spec's chain is as deterministic as its callers. Production
   *  takes the root's virtual-thread pool instead, so a job's IO never rides the thread that finished the one before. */
  def callerRuns[K]: KeyedSerial[K] = new KeyedSerial[K](_.run())
}
