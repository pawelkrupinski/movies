package services.review

import java.time.Instant

import org.mongodb.scala.ObservableFuture
import org.mongodb.scala.bson.{BsonArray, BsonDocument, BsonString, BsonValue}
import org.mongodb.scala.model.{Aggregates, Filters, Projections, Sorts}

/** The review reads of the listings themselves: their slot rows, their venues' own film pages and their feeds. */
trait MongoListingReads extends MongoReviewReads {
  import ReviewBson.*

  // The aggregation's BSON is built by hand: the driver's `Document(k -> v)` conversions do not resolve under explicit nulls.
  private def obj(fields: (String, BsonValue)*): BsonDocument = fields.foldLeft(BsonDocument())((doc, field) => doc.append(field._1, field._2))
  private def arr(values: BsonValue*): BsonArray = BsonArray.fromIterable(values)
  private def text(value: String): BsonString = BsonString(value)

  def slots(listingKeys: Seq[String]): Map[String, SlotFacts] =
    listingKeys.distinct.grouped(500).flatMap { keys =>
      await(collection(ReviewCollections.Slots).find(Filters.in("listingKey", keys*))
        .projection(Projections.include("listingKey", "slot", "updatedAt")).batchSize(tools.MongoReplies.Default).toFuture())
        .flatMap { d =>
          val b = d.toBsonDocument
          for  key <- string(b, "listingKey"); slot <- doc(b, "slot") 
            yield key -> SlotFacts(facts(slot, poster = "posterUrl"), instant(b, "updatedAt").getOrElse(Instant.EPOCH))
        }
    }.toMap

  def updatedSince(since: Instant): Map[String, Instant] = {
    val out = Map.newBuilder[String, Instant]
    scan(ReviewCollections.Slots, Filters.and(Filters.gte("updatedAt", java.util.Date.from(since)), Filters.exists("listingKey")),
      Projections.include("listingKey", "updatedAt"), tools.MongoReplies.Default) { batch =>
      batch.foreach { d => val b = d.toBsonDocument; for  k <- string(b, "listingKey"); at <- instant(b, "updatedAt")  do out += k -> at }
    }
    out.result()
  }

  def venuePages(urls: Seq[String]): Map[String, VenueFacts] =
    urls.distinct.grouped(200).flatMap { batch =>
      await(collection(ReviewCollections.VenuePages).find(Filters.and(Filters.in("page", batch*), Filters.exists("gone", false)))
        .sort(Sorts.ascending("readAt")).batchSize(tools.MongoReplies.Default).toFuture())
        .flatMap { d => val b = d.toBsonDocument; string(b, "page").map(_ -> facts(b, poster = "posterUrl")) }
    }.toMap

  def feeds(listings: Seq[(String, String)]): Map[(String, String), ListingFeed] = {
    val byVenue = listings.distinct.groupMap(_._1)(_._2)
    if byVenue.isEmpty then Map.empty
    else {
      // Only the listed films, and of their showtimes only the count and the span, leave the server. The films are
      // picked out of each venue's array before it is unwound: a venue's listing is its whole programme (US documents
      // average ~60 KB), and unwinding all of it to keep a few titles was most of a card page's build.
      def raw(film: String) = obj("$ifNull" -> arr(text(s"$film.movie.rawTitle"), text(s"$film.movie.title")))
      val raws = arr(byVenue.values.flatten.toSeq.distinct.map(text)*)
      val pipeline = Seq(
        Aggregates.`match`(Filters.in("_id", byVenue.keys.toSeq*)),
        Aggregates.project(obj("films" -> obj("$filter" -> obj("input" -> text("$films"), "as" -> text("film"),
          "cond" -> obj("$in" -> arr(raw("$$film"), raws)))))),
        Aggregates.unwind("$films"),
        Aggregates.project(obj(
          "raw" -> raw("$films"),
          "externalIds" -> text("$films.externalIds"),
          "poster" -> text("$films.posterUrl"),
          "screenings" -> obj("$size" -> obj("$ifNull" -> arr(text("$films.showtimes"), arr()))),
          "first" -> obj("$min" -> text("$films.showtimes.dateTime")),
          "last" -> obj("$max" -> text("$films.showtimes.dateTime"))))
      )
      await(collection(ReviewCollections.Listings).aggregate(pipeline).batchSize(tools.MongoReplies.Default).toFuture()).flatMap { d =>
        val b = d.toBsonDocument
        for  venue <- string(b, "_id"); raw <- string(b, "raw") if byVenue.get(venue).exists(_.contains(raw))  yield
          (venue, raw) -> ListingFeed.of(b.get("externalIds"),
            Option(b.get("screenings")).filter(_.isInt32).fold(0)(_.asInt32.getValue),
            instant(b, "first").map(localTime), instant(b, "last").map(localTime), string(b, "poster"))
      }.toMap
    }
  }
}
