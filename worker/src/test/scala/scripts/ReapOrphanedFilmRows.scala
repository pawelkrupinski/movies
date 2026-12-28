package scripts

import tools.CommandLine
import org.mongodb.scala.model.{Filters, Sorts}
import org.mongodb.scala.{Document, MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}
import services.movies.{MovieCodecs, MovieRepository, ScreeningsRepository, SlotsRepository, StoredMovieDto}
import tools.KeysetScan

import scala.concurrent.Await
import scala.concurrent.duration.*

/**
 * Reap `movie_slots` / `screenings` rows whose `movies` film is gone.
 *
 * Both side collections are keyed by `filmId` and are supposed to be emptied by
 * `MovieRepository.delete` / `deleteById` when their film leaves the corpus. One writer
 * never did: `MongoStagingFolder` deletes a group-merge loser with a direct in-transaction
 * `deleteOne` on `movies`, so its cinemas were left behind. Measured on prod PL
 * 2026-07-27: 888 `movie_slots` rows across 19 vanished films, plus 61 orphaned
 * `screenings` films from the same bypass predating the slot split.
 *
 * The fold now takes the side rows with it, so this closes out the rows already stranded
 * rather than a leak that is still running.
 *
 * SAFETY. Orphan status is decided against the live film-id set, and building that set is
 * the whole risk: a short read makes live films look deleted and would reap the cinemas of
 * films that are perfectly fine. So the corpus scan is keyset-paged and its completeness is
 * checked, and ANY shortfall aborts before a single delete. Deletes are also capped
 * (`--max`) so a surprise can only ever cost that many rows.
 *
 * Dry run by DEFAULT — pass `--apply` to delete.
 *
 *   . scripts/local-mirror/prod-tunnel.sh && ensure_prod_tunnel   # ssh forward to mongo-1
 *   MONGODB_DB=kinowo    sbt "worker/Test/runMain scripts.ReapOrphanedFilmRows"
 *   MONGODB_DB=kinowo    sbt "worker/Test/runMain scripts.ReapOrphanedFilmRows --apply"
 */
object ReapOrphanedFilmRows {

  case class Orphans(collection: String, films: Seq[String], rows: Int)

  /** The `filmId`s in `sideFilmIds` that `liveFilmIds` does not contain. Pure, so the
   *  spec pins the one decision that matters without Mongo. */
  def orphanFilmIds(liveFilmIds: Set[String], sideFilmIds: Seq[String]): Seq[String] =
    sideFilmIds.filterNot(liveFilmIds.contains).sorted

  val commandLine: CommandLine = CommandLine("ReapOrphanedFilmRows", "Deletes side-collection rows whose film is gone; a dry run unless --apply.",
    CommandLine.Flag("apply", "delete, rather than report"),
    CommandLine.Value("max", "n", "the most rows deleted", default = Some("5000")))

  /** Every live film id, keyset-paged; exits when the scan fell short, since a partial set would make live films look orphaned. */
  private def liveFilmIds(db: MongoDatabase): (Set[String], Int) = {
    val movies = db.withCodecRegistry(MovieCodecs.registry)
      .getCollection[StoredMovieDto](MovieRepository.Collection)

    // The live set, keyset-paged. `_id` only — the payload is irrelevant here and this
    // must not depend on a row decoding (the corpus this reaps from is the same one a
    // required-field DTO once made undecodable wholesale).
    val live      = Set.newBuilder[String]
    var liveCount = 0
    val complete  = KeysetScan.scan[StoredMovieDto](
      label          = "ReapOrphanedFilmRows corpus batch",
      paging = tools.MongoReplies.Paging(200, 4, 500),
      keyOf          = _._id,
      fetchPage      = (afterId, limit) => Await.result(
        movies.find(afterId.fold(Filters.empty())(Filters.gt("_id", _)))
          .sort(Sorts.ascending("_id")).limit(limit).toFuture(), 60.seconds),
      onIncomplete   = e => println(s"  corpus scan failed: ${e.getClass.getSimpleName}: ${e.getMessage}")
    )(batch => { live ++= batch.map(_._id); liveCount += batch.size })

    if !complete.isComplete then {
      println("  ABORT: the corpus scan fell short, so the live-film set is partial and every film it")
      println("  missed would look orphaned. Refusing to delete anything on a partial view.")
      sys.exit(2)
    }
    (live.result(), liveCount)
  }

  private def findOrphans(db: MongoDatabase, liveIds: Set[String]): Seq[Orphans] =
    Seq(SlotsRepository.Collection, ScreeningsRepository.Collection).map { name =>
      val side    = db.getCollection(name)
      val orphans = orphanFilmIds(liveIds, Await.result(side.distinct[String]("filmId").toFuture(), 60.seconds))
      val rows    = if orphans.isEmpty then 0
        else Await.result(side.countDocuments(Filters.in("filmId", orphans*)).toFuture(), 60.seconds).toInt
      println(s"  $name: ${orphans.size} orphaned film(s), $rows row(s)")
      orphans.take(5).foreach(f => println(s"    $f"))
      Orphans(name, orphans, rows)
    }

  private def deleteOrphans(db: MongoDatabase, found: Seq[Orphans]): Unit =
    found.foreach { o =>
      if o.films.nonEmpty then {
        val side: MongoCollection[Document] = db.getCollection(o.collection)
        val deleted = Await.result(
          side.deleteMany(Filters.in("filmId", o.films*)).toFuture(), 120.seconds).getDeletedCount
        println(s"  ${o.collection}: deleted $deleted row(s)")
      }
    }

  def main(args: Array[String]): Unit = {
    val arguments = commandLine.parseOrExit(args)
    val apply  = arguments.flag("apply")
    val max    = arguments.requiredInt("max")
    val (conn, db) = ScriptDatabase.open(_root_.settings.ProcessConfiguration.resolve())
    val dbName = db.name
    try {
      val (liveIds, liveCount) = liveFilmIds(db)
      println(s"ReapOrphanedFilmRows: $dbName${if apply then "" else " (dry run — pass --apply to delete)"}")
      println(s"  live films: $liveCount")

      val found = findOrphans(db, liveIds)

      val total = found.map(_.rows).sum
      if total == 0 then println("  nothing to reap.")
      else if total > max then {
        println(s"  ABORT: $total row(s) exceeds --max $max. That is more than a merge-loser leak should")
        println("  produce — check the live set is right before raising the cap.")
        sys.exit(2)
      } else if !apply then println(s"  would delete $total row(s). Re-run with --apply.")
      else deleteOrphans(db, found)
    } finally conn.close()
  }
}
