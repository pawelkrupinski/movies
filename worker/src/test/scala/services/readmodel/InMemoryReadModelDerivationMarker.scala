package services.readmodel

import java.util.concurrent.atomic.AtomicReference
import java.util.concurrent.atomic.AtomicBoolean
import scala.util.{Failure, Success, Try}

/** In-memory [[ReadModelDerivationMarker]]: starts at `initial`, and `unreadable` makes the next
 *  reads fail, as a Mongo read that timed out does. What is recorded is kept as
 *  [[MongoReadModelDerivationMarker]] stores it, written to BSON and read back. */
class InMemoryReadModelDerivationMarker(initial: Option[String] = None,
                                        initialProgress: Option[DerivationProgress] = None) extends ReadModelDerivationMarker {
  private val version = new AtomicReference[Option[DerivationVersion]](initial.map(DerivationVersion(_)))
  private val pass = new AtomicReference[Option[DerivationProgress]](initialProgress)
  val unreadable = new AtomicBoolean(false)
  def recorded(): Try[Option[DerivationVersion]] = readable(version.get)
  def record(version: DerivationVersion): Unit   =
    this.version.set(MongoReadModelDerivationMarker.versionOf(tools.BsonRoundTrip(MongoReadModelDerivationMarker.encode(version))))

  def progress(): Try[Option[DerivationProgress]]        = readable(pass.get)
  def recordProgress(progress: DerivationProgress): Unit =
    pass.set(Some(MongoReadModelDerivationMarker.progressOf(tools.BsonRoundTrip(MongoReadModelDerivationMarker.encode(progress)))))

  def current: Option[String]                  = version.get.map(_.value)
  def currentProgress: Option[DerivationProgress] = pass.get

  private def readable[A](value: A): Try[A] =
    if unreadable.get then Failure(new RuntimeException("derivation marker unreadable")) else Success(value)
}
