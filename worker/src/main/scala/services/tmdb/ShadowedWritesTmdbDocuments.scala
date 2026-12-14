package services.tmdb

import java.util.concurrent.ConcurrentHashMap

import org.bson.BsonDocument

/**
 * Documents read from somewhere else, every write kept HERE and never passed on: the base of a layer that replays or
 * captures a store without touching it (the question memory marking the gaps a replay met stays in the layer). A
 * document written here is read back as written -- a copy, so neither side's later edits reach the other -- and as an
 * answer projected as every store projects one ([[TmdbDocuments.project]]); every other id is the subclass's to read,
 * whole ([[unwritten]]) or as an answer ([[unwrittenAnswers]]).
 */
abstract class ShadowedWritesTmdbDocuments extends TmdbDocuments {
  private val written = TmdbKind.values.map(_ -> new ConcurrentHashMap[String, BsonDocument]()).toMap

  /** The whole documents of `ids`, none of them written here. */
  protected def unwritten(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument]
  /** The documents of `ids` as an answer reads them, none of them written here. */
  protected def unwrittenAnswers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument]

  final def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = {
    val (own, theirs) = ids.distinct.partition(written(kind).containsKey)
    own.map(id => id -> written(kind).get(id).clone()).toMap ++ unwritten(kind, theirs)
  }
  final override def answers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = {
    val (own, theirs) = ids.distinct.partition(written(kind).containsKey)
    own.map(id => id -> TmdbDocuments.project(kind, written(kind).get(id).clone())).toMap ++ unwrittenAnswers(kind, theirs)
  }
  final def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit = docs.foreach { case (id, d) => written(kind).put(id, d.clone()) }
}
