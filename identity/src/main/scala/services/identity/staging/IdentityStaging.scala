package services.identity.staging

import models.TmdbId
import java.time.Instant
import java.util.Date

import scala.collection.concurrent.TrieMap
import scala.concurrent.Await
import scala.concurrent.duration.*

import com.mongodb.client.model.{BulkWriteOptions, ReplaceOneModel, ReplaceOptions}
import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.model.{Filters, Projections}
import org.mongodb.scala.{MongoCollection, ObservableFuture, SingleObservableFuture}
import play.api.libs.json.{Json, OFormat}

/** One named value of what a take was decided on, as the screen lists it ("year" → "2013", "measure year.gap" → "0"). */
final case class StagedFact(name: String, value: String)

object StagedFact {
  given OFormat[StagedFact] = Json.format[StagedFact]
}

/** One listing of a staged cluster, as its venue bills it, and its facts as the identity model read them (none when the
 *  projection the worker last read did not read it, or in a document written before they were kept); for a moved take,
 *  `formerly` its facts before its venue last re-published it with others (none when the worker saw no such change). */
final case class StagedListing(venue: String, rawTitle: String, facts: Seq[StagedFact] = Nil, formerly: Seq[StagedFact] = Nil)

/** A decision's trace of one of its listings ([[services.identity.DecisionTrace.Node]]): its measures against the film,
 *  its score, the runner-up, the rules that took or refused it. */
final case class StagedNode(venue: String, rawTitle: String, facts: Seq[StagedFact])

object StagedNode {
  given OFormat[StagedNode] = Json.format[StagedNode]
}

/**
 * One question a staged cluster waits on, and what the worker's memory of asking it says (`QuestionMemory.outcome`):
 * `outcome` is one of [[StagedQuestion.Outcomes]] — `failed` with how many times in a row, when it is asked again
 * (epoch millis) and the host the failing request went to, when known.
 */
final case class StagedQuestion(kind: String, asker: String, text: String, outcome: String, attempts: Int = 0,
                                nextRetryAt: Option[Long] = None, host: Option[String] = None)

object StagedQuestion {
  val NotAttempted = "not-attempted"
  val Answered     = "answered"
  val Absent       = "absent"
  val Failed       = "failed"
  val Outcomes: Seq[String] = Seq(NotAttempted, Failed, Absent, Answered)
  given OFormat[StagedQuestion] = Json.format[StagedQuestion]
}

/** A cluster's take as the projection last wrote it: its film (and title, when the resolve read its record), basis and
 *  confidence; the film a no-match leans to; a fallback film's `source:id title`; why — the first lines of the decision's
 *  explanation (`ResolverDecision.explanationShown`), none in a document written before it was kept; the film's facts as
 *  its TMDB record states them (`filmFacts`), and the decision's trace of each listing shown (`nodes`). */
final case class StagedTake(film: Option[TmdbId], title: Option[String], basis: String, confidence: Double,
                            leaning: Option[TmdbId] = None, leaningTitle: Option[String] = None, fallback: Option[String] = None,
                            explanation: Seq[String] = Nil, filmFacts: Seq[StagedFact] = Nil, nodes: Seq[StagedNode] = Nil)

object StagedTake {
  given OFormat[StagedTake] = Json.using[Json.WithDefaultValues].format[StagedTake]
}

/**
 * One listing cluster on the staging screen (docs/design/identity-questions.md, "The staging screen"): STAGING while
 * its take waits on an answer (`resolvedAt` empty), RECENTLY RESOLVED once it stopped waiting — `resolution` says how:
 * `settled` (the same cluster waits on nothing now — or, never seen staging, a wait that began and ended between two
 * publishes, `since` its start), `regrouped` (its listings moved to another cluster, or left),
 * `decided` (a cluster of new listings that settled between two publishes, never seen waiting: most new films, asked
 * inline), or a settled cluster whose listings' film moved between two publishes — a late answer or new data — `gained`
 * (had none), `lost` (has none now) or `changed`, `trigger` what set the projection off (a scrape, an answer, the hourly
 * reconcile, a deploy); `was` is the TMDB film its listings held before, and `before` the take
 * they held — that film titled, the basis and confidence of the decision it came from, and why it was taken — beside
 * `take`, what they hold now and why (none in a document written before it was kept, nor for a new listing's).
 *
 * `listings` and `questions` are capped for the page; `listingCount`, `questionCount` and `attempted` (asked and come to
 * an answer, a durable non-answer or a failure: `QuestionMemory.attempted`) count them all. Times are epoch millis.
 */
final case class StagedCluster(key: String, listings: Seq[StagedListing], listingCount: Int, take: StagedTake,
                               modelGaps: Int, onTmdb: Boolean, questions: Seq[StagedQuestion], questionCount: Int,
                               attempted: Int, since: Long, resolvedAt: Option[Long] = None, resolution: Option[String] = None,
                               was: Option[TmdbId] = None, before: Option[StagedTake] = None, trigger: Option[String] = None) {
  def staging: Boolean = resolvedAt.isEmpty
}

object StagedCluster {
  val Settled   = "settled"
  val Regrouped = "regrouped"
  val Decided   = "decided"
  val Joined    = "joined"
  val Gained    = "gained"
  val Lost      = "lost"
  val Changed   = "changed"
  given OFormat[StagedListing] = Json.using[Json.WithDefaultValues].format[StagedListing]
  given OFormat[StagedCluster] = Json.format[StagedCluster]
}

/** A country's snapshot as a whole, written on every publish: when (`at`, epoch millis — a stale one is a worker that
 *  stopped publishing), how many clusters stage (`staging`, of which `shown` are listed) and resolved lately, and the
 *  open questions of the staging clusters by kind — and how many events the worker was never told since the last beat
 *  (`dropped`: its feed full, or failed publishes past what they keep), which the screen shows. */
final case class StagingBeat(at: Long, staging: Int, shown: Int, resolved: Int, openByKind: Map[String, Int], modelGaps: Int,
                             dropped: Option[Long] = None)

object StagingBeat {
  given OFormat[StagingBeat] = Json.format[StagingBeat]
}

/** One country's part of a read: its beat, the clusters written since the reader's cursor, and the keys of every
 *  cluster it holds now (a key the reader holds and this lacks is gone). `cursor`: what the next read passes for it. */
final case class StagingCountry(country: String, beat: Option[StagingBeat], changed: Seq[StagedCluster], keys: Seq[String],
                                cursor: Option[Instant])

/** A stored document of the staging collection, as the store holds it: a staging cluster's, a resolved one's or a
 *  country's beat. `expireAt`: when the database deletes it (a resolved cluster's), none kept until its writer deletes it. */
final case class StagingDoc(id: String, country: String, kind: String, updatedAt: Instant, body: String,
                            expireAt: Option[Instant] = None)

/** The index entry of a [[StagingDoc]]: everything but its body. */
final case class StagingEntry(id: String, country: String, kind: String, updatedAt: Instant)

/** Where the staging documents are kept: the narrow storage seam under [[IdentityStaging]], which owns every rule. */
trait StagingDocuments {
  def index(): Seq[StagingEntry]
  def bodies(ids: Seq[String]): Map[String, String]
  def put(docs: Seq[StagingDoc]): Unit
  def remove(ids: Seq[String]): Unit
}

/**
 * The staging screen's store: what a country's worker publishes of its identity stage's waits
 * (`IdentityStagingPublisher`), in that country's own database, and what the local screen (`scripts/identity-staging`)
 * reads from every country's database at once. The waits live in the worker's memory, not in Mongo, so they are
 * published here, one document per cluster.
 *
 * Bounded twice: a country's staging clusters (capped) are its publisher's, rewritten as they change and deleted once
 * they stop waiting (`CollectionRetention`: `Sweep`); each resolution — a cluster that settled, regrouped, was decided
 * or whose film moved — is written ONCE, its own document (a cluster that moves twice is listed twice), and deleted by
 * the database at its `expireAt` (a TTL index): the screen's history, kept across restarts.
 */
final class IdentityStaging(docs: StagingDocuments) {
  import IdentityStaging.*

  /** Every cluster `country` holds staging, as last published: what its worker resumes from after a restart. */
  def ofCountry(country: String): Seq[StagedCluster] = {
    val ids = clusterIdsOf(docs.index(), country)
    if ids.isEmpty then Nil else docs.bodies(ids).values.toSeq.flatMap(body => Json.parse(body).asOpt[StagedCluster])
  }

  /** `country`'s staging clusters written or rewritten (`upserts`), those it holds no more (`removed`, by key), the
   *  clusters resolved since its last publish (`resolved`, each kept until `keptFor` after it resolved), and its beat,
   *  all stamped with the beat's time, the publish's one read of the clock. */
  def publish(country: String, upserts: Seq[StagedCluster], removed: Iterable[String], beat: StagingBeat,
              resolved: Seq[StagedCluster] = Nil, keptFor: java.time.Duration = java.time.Duration.ZERO): Unit = {
    val now = Instant.ofEpochMilli(beat.at)
    if removed.nonEmpty then docs.remove(removed.iterator.map(clusterId(country, _)).toSeq)
    docs.put(upserts.map(c => StagingDoc(clusterId(country, c.key), country, ClusterKind, now, Json.stringify(Json.toJson(c)))) ++
      resolved.map(c => StagingDoc(resolvedId(country, c.key), country, ResolvedKind, now, Json.stringify(Json.toJson(c)),
        expireAt = Some(Instant.ofEpochMilli(c.resolvedAt.getOrElse(now.toEpochMilli)).plus(keptFor)))) :+
      StagingDoc(beatId(country), country, BeatKind, now, Json.stringify(Json.toJson(beat))))
  }

  /** Every country's part, its clusters written at or after its cursor in `since` (every one, without a cursor). At, not
   *  after: a publish whose writes straddle a read stamps all of them alike, and the rest arrive on the next read. */
  def read(since: Map[String, Instant]): Seq[StagingCountry] = {
    val byCountry = docs.index().groupBy(_.country)
    val wanted    = wantedIds(byCountry, since)
    partsOf(byCountry, if wanted.isEmpty then Map.empty[String, String] else docs.bodies(wanted), since)
  }
}

object IdentityStaging {
  /** The collection, in each country's database. */
  val Collection = "identity_staging"
  /** The store in `database`'s [[Collection]]; in memory without one. */
  def in(database: Option[org.mongodb.scala.MongoDatabase]): IdentityStaging =
    new IdentityStaging(database.fold[StagingDocuments](new InMemoryStagingDocuments)(db => new MongoStagingDocuments(db.getCollection(Collection))))
  /** The ids whose bodies a read of the entries `byCountry` needs: each country's beat and its clusters written at or after its
   *  cursor in `since` (every one, without a cursor). */
  private[staging] def wantedIds(byCountry: Map[String, Seq[StagingEntry]], since: Map[String, Instant]): Seq[String] =
    byCountry.toSeq.flatMap { case (country, entries) =>
      entries.filter(e => e.kind == BeatKind || since.get(country).forall(cursor => !e.updatedAt.isBefore(cursor))).map(_.id)
    }

  /** Of the `index`'s entries, the ids of `country`'s staging clusters (not its resolutions, nor its beat). */
  private[staging] def clusterIdsOf(index: Seq[StagingEntry], country: String): Seq[String] =
    index.filter(e => e.country == country && e.kind == ClusterKind).map(_.id)

  /** Every country's part, by country, from its entries and the `bodies` read of [[wantedIds]]. */
  private[staging] def partsOf(byCountry: Map[String, Seq[StagingEntry]], bodies: Map[String, String], since: Map[String, Instant]): Seq[StagingCountry] =
    byCountry.toSeq.sortBy(_._1).map { case (country, entries) =>
      val clusters = entries.filter(e => e.kind == ClusterKind || e.kind == ResolvedKind)
      StagingCountry(country,
        beat    = bodies.get(beatId(country)).flatMap(Json.parse(_).asOpt[StagingBeat]),
        changed = clusters.flatMap(e => bodies.get(e.id)).flatMap(Json.parse(_).asOpt[StagedCluster]),
        keys    = clusters.map(e => keyOf(country, e.id)),
        cursor  = clusters.map(_.updatedAt).maxOption.orElse(since.get(country)))
    }

  private val ClusterKind  = "cluster"
  private val ResolvedKind = "resolved"
  private val BeatKind     = "beat"
  private def clusterId(country: String, key: String): String  = s"$country|c|$key"
  private def resolvedId(country: String, key: String): String = s"$country|r|$key"
  private def keyOf(country: String, id: String): String       = id.stripPrefix(s"$country|c|").stripPrefix(s"$country|r|")
  private def beatId(country: String): String                 = s"$country|beat"
}

/** [[StagingDocuments]] in a country database's [[IdentityStaging.Collection]]. */
final class MongoStagingDocuments(collection: MongoCollection[Document]) extends StagingDocuments {
  import MongoStagingDocuments.*

  def index(): Seq[StagingEntry] =
    Await.result(collection.find().projection(Projections.exclude(Body)).batchSize(tools.MongoReplies.Default).toFuture(), Timeout)
      .flatMap(d => for
        id      <- d.get("_id").map(_.asString.getValue)
        country <- d.get(Country).map(_.asString.getValue)
        kind    <- d.get(Kind).map(_.asString.getValue)
        at      <- d.get(UpdatedAt).map(v => Instant.ofEpochMilli(v.asDateTime.getValue))
      yield StagingEntry(id, country, kind, at))

  def bodies(ids: Seq[String]): Map[String, String] =
    ids.distinct.grouped(Batch).flatMap { batch =>
      Await.result(collection.find(Filters.in("_id", batch*)).projection(Projections.include(Body))
        .batchSize(tools.MongoReplies.Default).toFuture(), Timeout)
        .flatMap(d => for  id <- d.get("_id"); body <- d.get(Body)  yield id.asString.getValue -> body.asString.getValue)
    }.toMap

  /** The TTL index that deletes a resolved cluster at its `expireAt`: made by the first write, so only a writer makes it. */
  private lazy val expiring: Unit = tools.MongoTtlIndex.ensure(collection, ExpireAt, 0, "IdentityStaging")

  def put(docs: Seq[StagingDoc]): Unit =
    docs.grouped(Batch).foreach { batch =>
      expiring
      val writes = batch.map(doc => new ReplaceOneModel[Document](Filters.eq("_id", doc.id), encode(doc), new ReplaceOptions().upsert(true)))
      Await.result(collection.bulkWrite(writes, new BulkWriteOptions().ordered(false)).toFuture(), Timeout)
    }

  def remove(ids: Seq[String]): Unit =
    ids.distinct.grouped(Batch).foreach(batch => Await.result(collection.deleteMany(Filters.in("_id", batch*)).toFuture(), Timeout))
}

object MongoStagingDocuments {
  private val Country   = "country"
  private val Kind      = "kind"
  private val UpdatedAt = "updatedAt"
  private val Body      = "body"
  private val ExpireAt  = "expireAt"
  private val Timeout   = 10.seconds
  private val Batch     = 500

  /** A staging document as stored. */
  def encode(doc: StagingDoc): Document = {
    val fields = Document("_id" -> doc.id, Country -> doc.country, Kind -> doc.kind, UpdatedAt -> new Date(doc.updatedAt.toEpochMilli), Body -> doc.body)
    doc.expireAt.fold(fields)(at => fields + (ExpireAt -> new Date(at.toEpochMilli)))
  }

  /** A stored staging document. */
  def decode(d: Document): StagingDoc =
    StagingDoc(d("_id").asString.getValue, d(Country).asString.getValue, d(Kind).asString.getValue,
      Instant.ofEpochMilli(d(UpdatedAt).asDateTime.getValue), d(Body).asString.getValue,
      d.get(ExpireAt).map(v => Instant.ofEpochMilli(v.asDateTime.getValue)))
}

/** [[StagingDocuments]] in memory, each written as [[MongoStagingDocuments]] stores it to BSON and read back: a spec's, and a
 *  worker's or web's with no database. */
final class InMemoryStagingDocuments extends StagingDocuments {
  private val held = TrieMap.empty[String, StagingDoc]
  private def stored(doc: StagingDoc) = MongoStagingDocuments.decode(tools.BsonRoundTrip(MongoStagingDocuments.encode(doc)))
  def index(): Seq[StagingEntry]                    = held.values.toSeq.map(d => StagingEntry(d.id, d.country, d.kind, d.updatedAt))
  def bodies(ids: Seq[String]): Map[String, String] = ids.flatMap(id => held.get(id).map(id -> _.body)).toMap
  def put(docs: Seq[StagingDoc]): Unit              = docs.foreach(d => held.update(d.id, stored(d)))
  def remove(ids: Seq[String]): Unit                = ids.foreach(held.remove)
}
