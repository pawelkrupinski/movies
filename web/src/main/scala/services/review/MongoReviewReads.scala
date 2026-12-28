package services.review

import scala.concurrent.Await
import scala.concurrent.duration.*

import org.bson.conversions.Bson
import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.{MongoCollection, MongoDatabase, ObservableFuture}
import tools.KeysetScan

/** What every review read stands on: one country's database on the local read-mirror ([[MongoReviewSource]]), each
 *  call bounded, a whole-collection read keyset-paged. */
trait MongoReviewReads {
  protected def db: MongoDatabase
  private val Timeout = 30.seconds
  protected def collection(name: String): MongoCollection[Document] = db.getCollection[Document](name)
  protected def await[A](f: scala.concurrent.Future[A]): A = Await.result(f, Timeout)

  /** A keyset scan of `name` under `filter`, projected — every page bounded, retried, `_id`-ordered. */
  protected def scan(name: String, filter: Bson, projection: Bson, batch: Int)(onBatch: Seq[Document] => Unit): Unit = {
    val outcome = KeysetScan.scan[Document](s"review $name", tools.MongoReplies.Paging(batch, 3, 200),
      keyOf = _.get("_id").map(ReviewBson.idText).getOrElse(""),
      fetchPage = (after, limit) => await(KeysetScan.page(collection(name), filter, after, limit, limit).projection(projection).toFuture()))(onBatch)
    if !outcome.isComplete then throw new IllegalStateException(s"review: $name read incomplete")
  }
}
