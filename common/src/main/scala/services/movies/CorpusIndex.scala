package services.movies

import java.util.concurrent.ConcurrentHashMap

import scala.jdk.CollectionConverters.*

import models.{CacheKey, FilmId}

/**
 * The permanent [[FilmId]] behind each resident key, and back — what the cache asks before every
 * write (is this key some other film's?) and on every change-stream apply (which key is this film
 * under now?), answered without a store round-trip. A retitle moves a key between ids' entries; the
 * id itself never changes — see `FilmId`.
 *
 * Kept AS ROWS ARE WRITTEN by the cache's write funnels, the only writers.
 */
private[movies] final class CorpusIndex {
  private val idByKey = new ConcurrentHashMap[CacheKey, FilmId]
  private val keyById = new ConcurrentHashMap[FilmId, CacheKey]
  // The two maps change together, one writer at a time; reads need no serialisation.
  private val writing = new tools.concurrent.SerialRunner

  /** Index film `id` under `key`, replacing whatever that key named before. */
  def put(key: CacheKey, id: FilmId): Unit = writing.run {
    forget(key)
    idByKey.put(key, id); keyById.put(id, key)
    ()
  }

  def remove(key: CacheKey): Unit = writing.run(forget(key))

  def idOf(key: CacheKey): Option[FilmId] = Option(idByKey.get(key))
  def keyOf(id: FilmId): Option[CacheKey] = Option(keyById.get(id))
  def holdsId(id: FilmId): Boolean        = keyById.containsKey(id)

  /** The whole map, for the specs comparing two caches' indexes. */
  private[movies] def snapshot: Map[CacheKey, FilmId] = writing.run(idByKey.asScala.toMap)

  // Only this key's own id: `put` on another key may already have claimed the id.
  private def forget(key: CacheKey): Unit =
    Option(idByKey.remove(key)).foreach(id => if keyById.get(id) == key then { val _ = keyById.remove(id) })
}
