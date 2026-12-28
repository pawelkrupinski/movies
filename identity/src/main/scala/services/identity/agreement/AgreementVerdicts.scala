package services.identity.agreement

import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.bson.{BsonArray, BsonDocument, BsonInt32, BsonInt64, BsonNull, BsonString, BsonValue}
import org.mongodb.scala.model.{Filters, ReplaceOneModel, ReplaceOptions}
import org.mongodb.scala.{MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}
import models.{ImdbId, ListingKey, TmdbId}
import services.identity.measures.{Film, Listing, ResolverDecision}
import services.identity.vocabulary.{BsonFields, Dependency, Receipt, VoterFamily}

/** One cluster's agreement verdict as stored: the digest of its listings, its RECEIPT (`reads`: everything its decision
 *  read — every family question, the record of the film TMDB leans to, every TMDB lookup its fill made, the year — each
 *  [[Dependency]] with the digest of the answer it got, none yet too; a model take's correction's, every question it
 *  asked too), the film the families agreed on, if any, and else the
 *  film a selected FILL rule takes ([[services.identity.agreement.UnifiedRules]]). A cache of a function of its inputs: it stands
 *  exactly while its listings and receipt do, and a filing of anything it read decides it again (docs/design/identity-no-drift.md). */
final case class StoredVerdict(id: String, listings: Long, reads: Map[Dependency, Long], agreed: Option[AgreedFilm], rules: String = "",
                               filled: Option[StoredFill] = None, correction: Option[StoredCorrection] = None,
                               /** Why no film was agreed on where a guard naming its reason refused the one the families
                                *  would take ([[Agreement.weighed]]): the line the decision explains it by. */
                               refused: Option[String] = None) {
  /** This verdict with its receipt held as a [[Receipt]], what a stage keeps a verdict as ([[VerdictIndex]]): the same reads
   *  in the same order, without a hash node and a boxed digest each. Itself when it is held so. */
  def kept: StoredVerdict = reads match {
    case _: Receipt => this
    case _          => copy(reads = Receipt.of(reads))
  }

  /** This verdict kept, each dependency of its receipt as `canonical` has it ([[Receipt.sharing]]). */
  def sharing(canonical: Dependency => Dependency): StoredVerdict = copy(reads = Receipt.of(reads).sharing(canonical))

  /** What its receipt read that no one had answered ([[Dependency.Unanswered]]), found once a verdict: each apply asks a
   *  kept verdict's again ([[ClusterVerdicts.unreached]]), and walked the whole receipt for them (DE 2026-12-03: a
   *  twentieth of a quiet tick). */
  lazy val unanswered: Seq[Dependency] = reads.iterator.collect { case (read, Dependency.Unanswered) => read }.toSeq
  /** The questions its receipt asked ([[Dependency.Asked]]), found once a verdict: what it waits on until each is answered
   *  or given up on ([[StageWaits.waitsOf]], read on every apply for every cluster). */
  lazy val asked: Set[services.identity.vocabulary.Question] = reads.keysIterator.collect { case Dependency.Asked(question) => question }.toSet
}

/** A model take's correction as stored ([[Correction]], under the id `correction|<cluster>`): the film it switched to
 *  and the line explaining it — `line` none where the evidence corrects nothing — and whether it was still waiting on an
 *  answer. What it read is its verdict's receipt (a filing of any of it decides it again). */
final case class StoredCorrection(film: Option[TmdbId], line: Option[String], waiting: Boolean) {
  def outcome: Option[Correction.Outcome] = line.map(Correction.Outcome(film, _))

  /** The model's `decision` as this correction takes it: withdrawn, or switched to its film, under its rule
   *  ([[Correction.ruleOf]]) — as the model took it where the evidence corrects nothing. */
  def takenAs(decision: ResolverDecision): ResolverDecision = outcome.fold(decision) { outcome =>
    val rule = Some(Correction.ruleOf(outcome))
    outcome.film.fold(AgreementTakes.taking(decision)(ResolverDecision.Basis.Withdrawn, outcome.line, film = None, rule = rule))(film =>
      AgreementTakes.taking(decision)(ResolverDecision.Basis.Corrected, outcome.line, film = Some(film), rule = rule))
  }
}

object StoredCorrection {
  /** What a take's stored correction stands on, read without decoding an answer or building a string: the film, its
   *  listings' keys and each one's poster and screening days — a take whose listings move is read afresh
   *  ([[AgreementCorrections]]). */
  def digestOf(decision: ResolverDecision, listingOf: ListingKey => Option[Listing]): Long =
    digestFrom(decision.film.hashCode, decision.members.iterator, listingOf, members = 0, facts = 0)

  /** [[digestOf]] over the keys `each` has left, `members` and `facts` summed so far: no box nor closure a key. */
  @scala.annotation.tailrec
  private def digestFrom(film: Int, each: Iterator[ListingKey], listingOf: ListingKey => Option[Listing], members: Int, facts: Int): Long =
    if !each.hasNext then (film.toLong << 32) ^ (members.toLong << 16) ^ (facts.toLong & 0xffffffffL)
    else {
      val key = each.next()
      val withListing = listingOf(key) match {
        case Some(listing) => facts + listing.poster.hashCode * 31 + listing.screenings.hashCode
        case None          => facts
      }
      digestFrom(film, each, listingOf, members + key.hashCode, withListing)
    }
}

/** The film a fill rule takes for a cluster: the rule's signal, the film's TMDB id or IMDb id, and the explanation line
 *  naming the rule, the guards it passed and the signals firing on the film. */
final case class StoredFill(rule: String, tmdb: Option[TmdbId], imdb: Option[ImdbId], line: String)

/** The storage seam of the agreement's verdicts, as [[services.identity.IdentityModelStore]] is the model's. */
trait AgreementVerdicts {
  def all(): Seq[StoredVerdict]
  /** Drop the verdicts `removed` names, then keep `added`. */
  def replace(removed: Set[String], added: Seq[StoredVerdict]): Unit
}

/** The verdicts as [[MongoAgreementVerdicts]] would hold them: each written through [[AgreementVerdicts.encode]] to BSON and
 *  read back. */
final class InMemoryAgreementVerdicts extends AgreementVerdicts {
  private val kept = new tools.concurrent.AtomicState(scala.collection.immutable.VectorMap.empty[String, StoredVerdict])
  private val stored = tools.BsonRoundTrip.via(AgreementVerdicts.encode, AgreementVerdicts.decode)
  def all(): Seq[StoredVerdict] = kept.get.values.toSeq
  def replace(removed: Set[String], added: Seq[StoredVerdict]): Unit = {
    val written = added.map(v => v.id -> stored(v))
    kept.update(held => held -- removed ++ written)
  }
}

/** The verdicts in `identity_agreements`, one document per cluster (`_id` its cluster key, [[ClusterKeys]]; a model
 *  take's correction under `correction|<key>`). Every call is awaited
 *  and lets a failure propagate; the stage writes only verdicts that moved. */
final class MongoAgreementVerdicts(db: MongoDatabase) extends AgreementVerdicts {
  import AgreementVerdicts.*
  private val Timeout = 60.seconds
  private lazy val collection: MongoCollection[Document] = db.getCollection[Document](Collection)

  def all(): Seq[StoredVerdict] =
    Await.result(collection.find().batchSize(tools.MongoReplies.Default).map(d => decode(d.toBsonDocument)).toFuture(), Timeout)

  def replace(removed: Set[String], added: Seq[StoredVerdict]): Unit = tools.MongoWriteErrors.counted(collection) {
    if removed.nonEmpty then removed.toSeq.grouped(WriteBatch).foreach(ids => Await.result(collection.deleteMany(Filters.in("_id", ids*)).toFuture(), Timeout))
    added.grouped(WriteBatch).foreach(batch => Await.result(collection.bulkWrite(batch.map(verdict =>
      ReplaceOneModel(Filters.equal("_id", verdict.id), Document(encode(verdict)), ReplaceOptions().upsert(true)))).toFuture(), Timeout))
  }
}

object AgreementVerdicts {
  val Collection = "identity_agreements"
  val WriteBatch = 500

  private def strings(values: Map[String, String]) =
    new BsonDocument(values.toSeq.sorted.map { case (k, v) => new org.bson.BsonElement(k, BsonString(v)) }.asJava)
  private def stringsOf(d: BsonDocument): Map[String, String] = d.asScala.map { case (k, v) => k -> v.asString.getValue }.toMap

  /** A verdict as BSON: the agreed film as the families' labels (and those leaning to it, and what corroborated it), their ids, its cross-ids and the title and year the
   *  explanation names — what taking it reads, not the whole record. */
  def encode(verdict: StoredVerdict): BsonDocument = new BsonDocument()
    .append("_id", BsonString(verdict.id))
    .append("listings", BsonInt64(verdict.listings))
    .append("rules", BsonString(verdict.rules))
    .append("reads", receiptOf(verdict.reads))
    .append("agreed", verdict.agreed.fold[BsonValue](BsonNull()) { film =>
      val d = new BsonDocument("families", BsonArray.fromIterable(film.families.toSeq.map(_.label).sorted.map(BsonString(_))))
        .append("ids", strings(film.ids.map { case (family, id) => family.label -> id }))
        .append("crossIds", strings(film.record.crossIds))
        .append("title", BsonString(film.record.film.title))
      if film.leaning.nonEmpty then { d.append("leaning", BsonArray.fromIterable(film.leaning.toSeq.map(_.label).sorted.map(BsonString(_)))): Unit }
      if film.corroborated.nonEmpty then { d.append("corroborated", BsonArray.fromIterable(film.corroborated.toSeq.sorted.map(BsonString(_)))): Unit }
      film.record.film.year.foreach(year => d.append("year", BsonInt32(year)))
      // every fact of the record: the take reads them again from a verdict a restart loads (its title and year above
      // for the readers of the stored documents)
      d.append("film", services.identity.IdentityAnswerBson.record(film.record.film))
      d
    })
    .append("correction", verdict.correction.fold[BsonValue](BsonNull()) { c =>
      val d = new BsonDocument("waiting", org.bson.BsonBoolean.valueOf(c.waiting))
      c.film.foreach(id => d.append("film", BsonInt32(id.value)))
      c.line.foreach(line => d.append("line", BsonString(line)))
      d
    })
    .append("filled", verdict.filled.fold[BsonValue](BsonNull()) { fill =>
      val d = new BsonDocument("rule", BsonString(fill.rule)).append("line", BsonString(fill.line))
      fill.tmdb.foreach(id => d.append("tmdb", BsonInt32(id.value)))
      fill.imdb.foreach(id => d.append("imdb", BsonString(id.value)))
      d
    })
    .append("refused", verdict.refused.fold[BsonValue](BsonNull())(BsonString(_)))

  /** A receipt as BSON: its entries as `[dependency, digest]` pairs, each dependency by its one encoding
   *  ([[Dependency.encode]]) — a value, never a field name, so no text a dependency names (a search's NUL, a listing
   *  key's) can break the document. */
  def receiptOf(reads: Map[Dependency, Long]): BsonArray =
    BsonArray.fromIterable(reads.toSeq.map { case (read, digest) => Dependency.encode(read) -> digest }.sorted.map { case (id, digest) =>
      BsonArray.fromIterable(Seq(BsonString(id), BsonInt64(digest)))
    })

  /** The receipt [[receiptOf]] stored, or one stored before it was (a document of the dependencies' ids, a correction's
   *  digests apart): each id parsed by the one codec, one it no longer names kept as [[Dependency.Unparsed]]. */
  def receipt(stored: BsonValue): Map[Dependency, Long] = Receipt.of(stored match {
    case pairs: BsonArray =>
      pairs.getValues.asScala.map(_.asArray.getValues).map(pair => Dependency.parse(pair.get(0).asString.getValue) -> pair.get(1).asInt64.getValue).toMap
    case legacy: BsonDocument => legacy.asScala.map { case (id, digest) => Dependency.parse(id) -> digest.asInt64.getValue }.toMap
    case _                    => Map.empty[Dependency, Long]
  })

  def decode(d: BsonDocument): StoredVerdict = {
    val byLabel = VoterFamily.values.map(f => f.label -> f).toMap
    StoredVerdict(d.getString("_id").getValue, d.getInt64("listings").getValue,
      receipt(d.get("reads")),
      Option(d.get("agreed")).filter(_.isDocument).map(_.asDocument).map { a =>
        val film = Option(a.get("film")).filter(_.isDocument).fold(
          Film(a.getString("title").getValue, None, Nil, Option(a.get("year")).map(_.asInt32.getValue), None, None, None, None))(
          f => services.identity.IdentityAnswerBson.recordOf(f.asDocument))
        AgreedFilm(a.getArray("families").getValues.asScala.flatMap(v => byLabel.get(v.asString.getValue)).toSet,
          SourceRecord(film, stringsOf(a.getDocument("crossIds"))),
          stringsOf(a.getDocument("ids")).flatMap { case (label, id) => byLabel.get(label).map(_ -> id) },
          BsonFields.elementsOf(a, "leaning").flatMap(v => byLabel.get(v.asString.getValue)).toSet,
          BsonFields.stringsOf(a, "corroborated").toSet)
      }, Option(d.get("rules")).filter(_.isString).fold("")(_.asString.getValue),
      Option(d.get("filled")).filter(_.isDocument).map(_.asDocument).map(f => StoredFill(f.getString("rule").getValue,
        Option(f.get("tmdb")).map(id => TmdbId(id.asInt32.getValue)), Option(f.get("imdb")).map(id => ImdbId(id.asString.getValue)), f.getString("line").getValue)),
      Option(d.get("correction")).filter(_.isDocument).map(_.asDocument).map(c => StoredCorrection(Option(c.get("film")).map(id => TmdbId(id.asInt32.getValue)),
        Option(c.get("line")).map(_.asString.getValue), c.getBoolean("waiting").getValue)),
      Option(d.get("refused")).filter(_.isString).map(_.asString.getValue))
  }
}
