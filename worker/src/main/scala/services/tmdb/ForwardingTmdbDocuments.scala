package services.tmdb

import org.bson.BsonDocument
import scala.annotation.unused
import services.identity.vocabulary.Hit

/**
 * `inner`'s documents, every read and write forwarded as asked: the base of a layer over the store's documents that
 * changes a few of them (keeps answers, coalesces round-trips, appends to the history) and leaves the rest as they were.
 * Each read is forwarded, never left to [[TmdbDocuments]]' defaults: those read through `get`, which would bypass the
 * inner store's own answers (its projection, or the cache that keeps them).
 *
 * A layer that only watches or filters reads (counts them, pauses on one, withholds some ids) writes a READ HOOK instead
 * of a member: [[aroundGet]] for a whole-document read, [[aroundAnswers]] for an answer read (`answers`,
 * `answersReadThrough`), each handed the read to make, or [[withheld]] to hide ids from both alike (what each defaults to filter by). `filmHits`
 * is forwarded whole, as it was: a hook on answers does not see it.
 */
abstract class ForwardingTmdbDocuments(inner: TmdbDocuments) extends TmdbDocuments {
  /** Is `id` of `kind` hidden from every read: what [[aroundGet]] and [[aroundAnswers]] both filter by, for a layer that
   *  withholds some ids and otherwise reads as asked. */
  // unused by the default, which hides nothing: a filtering layer reads them
  protected def withheld(@unused kind: TmdbKind, @unused id: String): Boolean = false
  /** Makes `read`, a whole-document read of `kind`'s `ids`, and returns what it should. */
  // `ids` unused by the default, which filters what was read: a watching hook reads them
  protected def aroundGet(kind: TmdbKind, @unused ids: Seq[String])(read: => Map[String, BsonDocument]): Map[String, BsonDocument] =
    visible(kind, read)
  /** Makes `read`, an answer read of `kind`'s `ids`, and returns what it should. */
  // `ids` unused by the default, which filters what was read: a watching hook reads them
  protected def aroundAnswers(kind: TmdbKind, @unused ids: Seq[String])(read: => Map[String, BsonDocument]): Map[String, BsonDocument] =
    visible(kind, read)

  private def visible(kind: TmdbKind, read: Map[String, BsonDocument]): Map[String, BsonDocument] =
    read.filterNot { case (id, _) => withheld(kind, id) }

  def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = aroundGet(kind, ids)(inner.get(kind, ids))
  override def answers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = aroundAnswers(kind, ids)(inner.answers(kind, ids))
  override def filmHits(ids: Seq[String]): Map[String, Hit] = inner.filmHits(ids)
  override def answersReadThrough(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] =
    aroundAnswers(kind, ids)(inner.answersReadThrough(kind, ids))
  def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit = inner.put(kind, docs)
}
