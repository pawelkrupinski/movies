package tools

import scala.util.Try

import org.mongodb.scala.{MongoCollection, Observable}

/** A best-effort Mongo write nobody waits for: the caller already holds the value (a mirror, an in-front cache), so a
 *  write that fails must never break its loop. */
object MongoDetachedWrite {

  /** Starts `write` without waiting for it. Its failure goes to `onFailure` whether the driver reports it later or
   *  throws while starting it -- a closed client (a hot reload, a shutdown race) throws `IllegalStateException: state
   *  should be: open` from `subscribe` itself, before any subscription exists. */
  def start[A](write: => Observable[A])(onFailure: Throwable => Unit): Unit =
    Try(write.subscribe((_: A) => (), onFailure)).failed.foreach(onFailure)

  /** `collection` written `{w:1, j:false}` ([[MongoWriteConcerns.Bookkeeping]]): for a collection whose writes are detached and
   *  recoverable, so none waits for the journal. */
  def unjournaled[A](collection: MongoCollection[A]): MongoCollection[A] = collection.withWriteConcern(MongoWriteConcerns.Bookkeeping)
}
