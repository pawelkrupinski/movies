package tools

import java.util.concurrent.{CompletableFuture, CountDownLatch, ExecutionException}

/** Waiting for a [[CompletableFuture]] the way [[HttpTransport]] needs: on a latch, NOT in `CompletableFuture.get`
 *  (which `HttpClient.send` uses). On a ForkJoinPool worker, `get` first runs async tasks queued on that worker, on
 *  this thread, inside the wait. A caller that fans reads out with `CompletableFuture.runAsync` and holds a slot across
 *  each (HostPacing) then has a queued read wait for a slot this very thread's outer frames hold -- a deadlock at 0%
 *  CPU, two IMDb POSTs hung 23+ minutes in an identity capture. A latch just parks; once it opens the result is in,
 *  and `get` returns at once. */
object FutureAwait {

  /** The future's result; a failure is rethrown as its cause (an `HttpTimeoutException`, a `ConnectException`, ...),
   *  and an interrupt cancels the future before it propagates. */
  def join[A](exchange: CompletableFuture[A]): A = {
    val done = new CountDownLatch(1)
    exchange.whenComplete((_, _) => done.countDown())
    try { done.await(); exchange.get() }
    catch {
      case failure: ExecutionException if failure.getCause != null => throw failure.getCause
      case interrupted: InterruptedException => exchange.cancel(true); throw interrupted
    }
  }
}
