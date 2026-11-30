package tools

import scala.util.Try

import org.mongodb.scala.Document

/** What [[MongoTtlIndex]] decides about a TTL index, over what it has read: which of the four things to do about the
 *  index a collection carries against the expiry wanted, whether a rebuilt index reads back right, and which index of a
 *  `listIndexes` answer is the TTL one. Pure: the reads, drops, creates, gauge and log lines are [[MongoTtlIndex]]'s. */
object TtlIndexDecision {

  sealed trait Action
  /** The indexes could not be read: it says nothing about the index, so it is left as it is. */
  final case class Unreadable(exception: Throwable) extends Action
  /** The index already expires after the wanted seconds. */
  case object Agrees extends Action
  /** The index `index` expires after `actual` seconds, not the wanted. */
  final case class Disagrees(index: String, actual: Long) extends Action
  /** No TTL index on the field. */
  case object Absent extends Action

  def decide(current: Try[Option[(String, Long)]], wantedSeconds: Long): Action =
    current.fold(Unreadable(_), {
      case Some((_, actual)) if actual == wantedSeconds => Agrees
      case Some((index, actual))                        => Disagrees(index, actual)
      case None                                         => Absent
    })

  /** What a rebuilt index's read-back says, `None` when it expires after `wantedSeconds`: otherwise how it read. Unreadable
   *  counts as a mismatch, since the index was just dropped and "could not look" may well mean "there is none". */
  def readBackMismatch(readBack: Try[Option[Long]], wantedSeconds: Long): Option[String] =
    readBack match {
      case scala.util.Success(Some(actual)) if actual == wantedSeconds => None
      case other => Some(other.fold(e => s"UNREADABLE (${e.getMessage})", _.fold("ABSENT")(_.toString)))
    }

  /** The single-field TTL index on `field` among `indexes`: its name and `expireAfterSeconds`. */
  def ttlIndexOn(indexes: Seq[Document], field: String): Option[(String, Long)] =
    indexes.flatMap { index =>
      for {
        keys    <- index.get("key").collect { case keys: org.bson.BsonDocument => keys } if keys.size == 1 && keys.containsKey(field)
        name    <- index.get("name").collect { case name: org.bson.BsonString => name.getValue }
        seconds <- index.get("expireAfterSeconds").collect { case seconds: org.bson.BsonNumber => seconds.longValue() }
      } yield name -> seconds
    }.headOption
}
