package tools

import tools.DriverEquality.given

import java.util.concurrent.TimeUnit

import scala.jdk.CollectionConverters.*

import org.bson.{BsonDocument, BsonInt64, BsonNumber, BsonValue}
import org.mongodb.scala.model.IndexOptions

/** What [[MongoIndex]] decides about an index, over the specs it has read: which existing index a wanted one is settled
 *  against, and whether that index already is the wanted one, can be converted to it in place, or must be left for an
 *  operator. Pure: the reads, the `collMod`s and the log lines are [[MongoIndex]]'s. */
object IndexSettlement {

  /** What to do with the wanted index, given the one already on its keys. */
  sealed trait Settlement
  /** The existing index is the wanted one. */
  case object Keep extends Settlement
  /** Convert the existing plain index `index` to unique in place. */
  final case class Convert(index: String) extends Settlement
  /** Leave the existing index serving; `line` is the ERROR to log for an operator. */
  final case class Refuse(reason: String, line: String) extends Settlement

  def settle(existing: BsonDocument, wantedName: String, options: IndexOptions, ns: String, label: String): Settlement = {
    val existingUnique = existing.getBoolean("unique", org.bson.BsonBoolean.FALSE).getValue
    if comparable(existing) != wantedComparable(options) then {
      val reason = s"the existing index ${existing.toJson} differs in more than uniqueness"
      Refuse(reason, s"$label: cannot build `$wantedName` on $ns in place — $reason; the old index is kept. Rebuild it by hand.")
    } else if existingUnique == options.isUnique then Keep
    else if options.isUnique then Convert(existing.getString("name").getValue)
    else {
      val reason = s"the existing index ${existing.toJson} is unique and a plain one is wanted"
      Refuse(reason, s"$label: cannot build `$wantedName` on $ns — $reason; the unique index is kept.")
    }
  }

  /** Of `indexes`, the one on `keys` named `name`, else the first on `keys`. */
  def onSameKeys(indexes: Seq[BsonDocument], keys: BsonDocument, name: String): Option[BsonDocument] = {
    val wantedKeys = normalisedKeys(keys)
    val sameKeys = indexes.filter(index => Option(index.get("key")).collect { case key: BsonDocument => normalisedKeys(key) }.contains(wantedKeys))
    sameKeys.find(_.getString("name").getValue == name).orElse(sameKeys.headOption)
  }

  /** Mongo's own default name: `field_1_other_-1`. */
  def defaultName(keys: BsonDocument): String =
    keys.entrySet.asScala.map(entry => s"${entry.getKey}_${render(entry.getValue)}").mkString("_")

  private def render(value: BsonValue): String = value match {
    case number: BsonNumber if number.isInt32 || number.isInt64 => number.longValue.toString
    case number: BsonNumber                                     => number.doubleValue.toString
    case other if other.isString                                => other.asString.getValue
    case other                                                  => other.toString
  }

  /** The options an index spec carries that matter here, uniqueness aside. */
  private val Ignored = Set("v", "key", "name", "ns", "background", "unique", "prepareUnique")

  private def comparable(index: BsonDocument): Map[String, BsonValue] =
    index.entrySet.asScala.collect {
      case entry if !Ignored(entry.getKey) => entry.getKey -> normalised(entry.getValue)
    }.toMap.filterNot { case (key, value) => key == "sparse" && value == org.bson.BsonBoolean.FALSE }

  private def wantedComparable(options: IndexOptions): Map[String, BsonValue] =
    Seq(
      Option.when(options.isSparse)("sparse" -> (org.bson.BsonBoolean.TRUE: BsonValue)),
      Option(options.getPartialFilterExpression).map(filter => "partialFilterExpression" -> (filter.toBsonDocument: BsonValue)),
      Option(options.getExpireAfter(TimeUnit.SECONDS)).map(seconds => "expireAfterSeconds" -> normalised(new BsonInt64(seconds)))
    ).flatten.toMap

  /** A whole number in whichever BSON width it was stored: `1`, `1L` and `1.0` alike. */
  private def normalised(value: BsonValue): BsonValue = value match {
    case number: BsonNumber if number.doubleValue == number.longValue.toDouble => new BsonInt64(number.longValue)
    case other                                                                 => other
  }

  private def normalisedKeys(keys: BsonDocument): Seq[(String, BsonValue)] =
    keys.entrySet.asScala.toSeq.map(entry => entry.getKey -> normalised(entry.getValue))
}
