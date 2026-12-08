package services.tmdb

import scala.jdk.CollectionConverters.*

import org.bson.{BsonDocument, BsonInt32, BsonString}
import org.mongodb.scala.bson.BsonArray
import services.identity.IdentityAnswerBson
import services.identity.agreement.{Showing, SourceHit, SourceRecord}
import services.identity.vocabulary.{BsonFields, ScreeningDays}

/** The documents [[FamilyAnswerStore]] files: what a family answered, as the BSON document kept under each question's id
 *  (a search's hits, a programme's showings, a film's record) and read back from it. */
object FamilyAnswerBson {
  def hitsDoc(found: Seq[SourceHit]): BsonDocument =
    new BsonDocument("hits", BsonArray.fromIterable(found.map { hit =>
      val d = new BsonDocument("id", BsonString(hit.id)).append("title", BsonString(hit.title))
      hit.originalTitle.foreach(t => d.append("originalTitle", BsonString(t)))
      hit.year.foreach(y => d.append("year", BsonInt32(y)))
      d
    }))
  def hitsOf(d: BsonDocument): Seq[SourceHit] =
    BsonFields.documentsOf(d, "hits").map { h =>
      SourceHit(h.getString("id").getValue, h.getString("title").getValue, Option(h.get("originalTitle")).map(_.asString.getValue),
        Option(h.get("year")).map(_.asInt32.getValue))
    }

  /** A programme as two parallel arrays — each film's id, and its days as epoch days — the fields the join reads. */
  def showingsDoc(found: Seq[Showing]): BsonDocument =
    new BsonDocument("films", BsonArray.fromIterable(found.map(showing => BsonString(showing.film))))
      .append("days", BsonArray.fromIterable(found.map(showing => BsonArray.fromIterable(showing.days.days.map(day => BsonInt32(day.toEpochDay.toInt))))))
  def showingsOf(d: BsonDocument): Seq[Showing] =
    BsonFields.elementsOf(d, "films").zip(d.getArray("days").getValues.asScala).map { case (film, days) =>
      Showing(film.asString.getValue, ScreeningDays.of(days.asArray.getValues.asScala.map(day => java.time.LocalDate.ofEpochDay(day.asInt32.getValue.toLong))))
    }

  def recordDoc(found: Option[SourceRecord]): BsonDocument = found.fold(new BsonDocument("record", org.bson.BsonNull()))(r =>
    new BsonDocument("record", IdentityAnswerBson.film(Some(r.film)))
      .append("crossIds", new BsonDocument(r.crossIds.toSeq.sortBy(_._1).map { case (k, v) => new org.bson.BsonElement(k, BsonString(v)) }.asJava)))
  def recordOf(d: BsonDocument): Option[SourceRecord] =
    Option(d.get("record")).flatMap(IdentityAnswerBson.filmOf).map(film => SourceRecord(film,
      Option(d.get("crossIds")).filter(_.isDocument).fold(Map.empty[String, String])(_.asDocument.asScala.map { case (k, v) => k -> v.asString.getValue }.toMap)))
}
