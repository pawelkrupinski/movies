package services.identity

import scala.concurrent.Await
import scala.concurrent.duration.DurationInt
import scala.util.chaining.scalaUtilChainingOps

import models.{ListingKey, TmdbId}
import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.bson.{BsonArray, BsonDocument, BsonInt32, BsonNull, BsonString, BsonValue}
import org.mongodb.scala.model.{Filters, IndexModel, Indexes, Projections, ReplaceOneModel, ReplaceOptions}
import org.mongodb.scala.{MongoCollection, MongoDatabase, ObservableFuture, SingleObservableFuture}
import services.identity.measures.{DecisionTrace, IdentityMeasures}
import services.identity.vocabulary.{BsonFields, DocumentDigest, ListingKeyBson, RuleId}

/** Which rules decided one listing ([[DecisionTrace]], plus the title rules its title took), filed under its
 *  family: the record `identity_traces` keeps per listing, so a listing's rules and a rule's listings are each
 *  one indexed read. Never read by the resolver, its take-up or the web: written beside the families only.
 *  @param rules   rule ids by kind — `accept:`, `pooled:`, `veto:`, `join:`, `apart:`, `title:`, `format:`
 *  @param vetoedBy the member listing whose own evidence denied the cluster's best film, when one did
 *  @param refusals for a listing no rule took alone, each rule's refusal: its condition, the candidate it weighed
 *                  and what that candidate's evidence said — the detail behind each `refused:` rule id
 *  @param searched for such a listing, each query it asked and how many films it found (or that it went unanswered)
 *  @param candidates its best candidates as scored (five when no rule took it; the runner-up it beat when one did)
 *  @param blocker  for a listing left with no film, what stopped it ([[DecisionTrace.blockerOf]]) — what the
 *                  unresolved listings are ranked by, the next win first */
final case class ListingTrace(listing: ListingKey, family: StoredFamilyId, film: Option[TmdbId], basis: String, rules: Seq[RuleId],
                              vetoedBy: Option[String], evidence: Seq[String] = Nil, weighedFilm: Option[TmdbId] = None,
                              refusals: Seq[DecisionTrace.Refusal] = Nil, searched: Seq[String] = Nil,
                              candidates: Seq[String] = Nil, blocker: Option[String] = None)

object ListingTrace {
  /** The traces of `family`'s listings: each decision's rules for its members ([[DecisionTrace.rulesOf]]), and
   *  the title rules each member's title took (`titleRules`, by venue and raw title). */
  def of(familyId: StoredFamilyId, family: IdentityResolver.RegionFamily, titleRules: ListingKey => Seq[String],
         calibration: Option[IdentityCalibration] = None): Seq[ListingTrace] =
    family.decisions.flatMap { decision =>
      decision.members.map { key =>
        val node = decision.trace.nodes.get(key)
        ListingTrace(key, familyId, decision.film, decision.basis.toString, decision.trace.rulesOf(key) ++ titleRules(key).map(RuleId(_)),
          decision.trace.vetoed.flatMap(_.by),
          calibration.zip(node).fold(Seq.empty[String]) { case (c, n) => c.evidence(IdentityMeasures.ListingFilm, n.measures) },
          node.flatMap(_.candidate), node.fold(Seq.empty[DecisionTrace.Refusal])(_.refusals),
          node.fold(Seq.empty[String])(_.searched), node.fold(Seq.empty[String])(_.candidates),
          if decision.film.isDefined then None else node.flatMap(_.blocker).orElse(Some("pooled:no-film")))
      }
    }
}

/** One family's traces as a store receives them (from a settled family, [[IdentityTraceStore.settle]]): its id, and
 *  how to BUILD them — lazily, by the store, off the resolver's thread for one that writes them
 *  ([[MongoIdentityTraceStore]]), so a store writing in batches holds one batch, not a restore's whole corpus. */
final case class FamilyTraces(family: StoredFamilyId, build: () => IterableOnce[ListingTrace])

object FamilyTraces {
  /** Traces already built, filed by their family. */
  def of(traces: Seq[ListingTrace]): Seq[FamilyTraces] =
    traces.groupBy(_.family).toSeq.sortBy(_._1).map { case (family, own) => FamilyTraces(family, () => own) }
}

/** Where the traces go: replaced a family at a time, as the families themselves are. */
trait IdentityTraceStore extends IdentityTraceSink {
  /** The settled families' traces, each built by [[ListingTrace.of]] when the store asks for it. */
  final def settle(removed: Set[StoredFamilyId], settled: Seq[SettledFamily]): Unit =
    replace(removed, settled.map(s => FamilyTraces(s.id, () => ListingTrace.of(s.id, s.family, s.titleRules, s.calibration))))

  /** Drop the traces of the families `removed` names, then keep what `added` builds. A family handed over again is
   *  removed in the same call or an earlier one (the model re-resolved it), so its earlier traces never stand beside. */
  def replace(removed: Set[StoredFamilyId], added: Seq[FamilyTraces]): Unit
  /** Stop writing: what is still queued is dropped, and a later [[replace]] keeps nothing. */
  def close(): Unit = ()
}

object IdentityTraceStore {
  /** Keeps nothing, and builds nothing: a model whose decisions no one reads the rules of. */
  val Discard: IdentityTraceStore = (_: Set[StoredFamilyId], _: Seq[FamilyTraces]) => ()
}

/** The traces in `identity_traces`: one document per listing, `_id` its serialised key, indexed on its family (what a
 *  family's replace drops). */
final class MongoIdentityTraceStore(db: MongoDatabase, threadPools: tools.ThreadPools) extends IdentityTraceStore {
  import MongoIdentityTraceStore.*
  private val Timeout = 60.seconds
  private val logger  = play.api.Logger(getClass)
  private val documentsWritten = new java.util.concurrent.atomic.AtomicLong
  // One writer thread, each family's drop and write landing in the order the model replaced it; a resolve only
  // hands its families over. A trace is diagnostics: a failed write is logged and never fails a projection.
  private val writes = new CoalescedTraceWrites(write, (removed, e) =>
    logger.error(s"identity traces: ${removed.size} family drop(s) and their re-resolved traces not written: $e"),
    threadPools.singleThreadExecutor("identity-traces", CoalescedTraceWrites.Queued))

  def replace(removed: Set[StoredFamilyId], added: Seq[FamilyTraces]): Unit = writes.replace(removed, added)

  /** Its thread stopped, before the Mongo connection it writes through closes: what waits is dropped unbuilt. */
  override def close(): Unit = writes.close()

  /** Waits for every handed-over write: for a test, or a shutdown that wants them in. */
  def flush(): Unit = writes.flush()

  /** How many trace documents this store has replaced or deleted — those whose content moved. */
  def written: Long = documentsWritten.get
  private lazy val collection: MongoCollection[Document] = {
    val c = db.getCollection[Document](Collection)
    Await.result(c.createIndexes(IndexModels).toFuture(), Timeout): Unit
    c
  }

  // A batch at a time: a restore hands over every listing's trace (~100k on worker-us), and one bulk write of them all
  // held every document at once and ran into its own timeout.
  //
  // Only what moved is written: a trace whose content digest matches the stored one is left alone, and a removed
  // family's documents are deleted only where no new trace names them. A rules change re-resolves every family on
  // the next boot, and rewrote all ~165k traces as a delete and an upsert each, 500-1,100 Mongo writes a second for
  // minutes, for decisions that had not changed (`IncrementalResolver.restore` drops only what it did not decide again).
  private def write(removed: Set[StoredFamilyId], added: IterableOnce[ListingTrace]): Unit = {
    val before = if removed.isEmpty then Set.empty[String] else
      Await.result(collection.find(Filters.in("family", removed.toSeq.map(_.value)*)).projection(Projections.include("_id"))
        .batchSize(tools.MongoReplies.Default).toFuture(), Timeout)
        .flatMap(_.get("_id").collect { case id if id.isString => id.asString.getValue }).toSet
    val kept = scala.collection.mutable.HashSet.empty[String]
    added.iterator.grouped(WriteBatch).foreach { batch =>
      val docs = batch.map(trace => ListingKey.serialised(trace.listing) -> DocumentDigest.of(encode(trace), DigestField))
      kept ++= docs.map(_._1)
      val written = DocumentDigest.writeMoved(collection, docs.toSeq, DigestField, Timeout)((id, doc) =>
        ReplaceOneModel(Filters.equal("_id", id), Document(doc), ReplaceOptions().upsert(true)))
      documentsWritten.addAndGet(written.toLong)
    }
    (before -- kept).grouped(WriteBatch).foreach { gone =>
      Await.result(collection.deleteMany(Filters.in("_id", gone.toSeq*)).toFuture(), Timeout): Unit
      documentsWritten.addAndGet(gone.size.toLong)
    }
  }
}

/**
 * The hand-overs a trace store writes on ONE thread, coalesced while that thread is busy: a family removed after it
 * was handed over is never built (its traces would be dropped by the removal anyway), and a family handed over
 * again replaces its earlier hand-over. What waits is at most one hand-over per family and the ids removed — never
 * one queued task per model update: each held its families' decisions with their full traces, and a slow store
 * under a take-up's or a fill's event stream queued them without bound.
 *
 * Writing the coalesced removals first, then every pending family's traces, ends in what writing each hand-over in
 * turn would: a family's traces handed over after a removal are written after it, and one removed after its
 * hand-over is dropped from what waits.
 */
private[identity] final class CoalescedTraceWrites(write: (Set[StoredFamilyId], Iterator[ListingTrace]) => Unit,
                                                   failed: (Set[StoredFamilyId], Throwable) => Unit,
                                                   /** The one writer thread ([[CoalescedTraceWrites.Queued]] deep), which [[close]] stops. */
                                                   writer: java.util.concurrent.ExecutorService) {
  import CoalescedTraceWrites.Waiting

  // What waits is one immutable value, changed by compare-and-set: a hand-over never waits on the write under way.
  private val held = new tools.concurrent.AtomicState(Waiting.Empty)
  // Whether a drain of what waits is queued or running on the writer: a hand-over queues one only when none is, so the
  // writer's queue holds at most a drain and the flushes' markers.
  private val scheduled = new java.util.concurrent.atomic.AtomicBoolean(false)

  def replace(gone: Set[StoredFamilyId], added: Seq[FamilyTraces]): Unit = if held.modify(_.handedOver(gone, added)) then wake()

  /** A drain queued on the writer, unless one is queued or running already. */
  private def wake(): Unit = if scheduled.compareAndSet(false, true) then writer.execute(() => drain())

  /** How many families' traces wait to be built and written. */
  def waiting: Int = held.get.pending.size

  /** Waits until everything handed over is written (or dropped by [[close]]): a marker queued behind the drain, which
   *  writes everything handed over before it ends. */
  def flush(): Unit =
    try { writer.submit((() => ()): Runnable).get(): Unit }
    catch { case _: java.util.concurrent.RejectedExecutionException | _: java.util.concurrent.CancellationException => () }

  /** Drops what waits, keeps nothing handed over later, and stops the writer thread -- interrupting a write under way --
   *  waiting for it to end, so nothing writes through a connection closed after this. */
  def close(): Unit = {
    held.update(_ => Waiting.Closed)
    writer.shutdownNow()
    writer.awaitTermination(CoalescedTraceWrites.CloseWithin.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
    ()
  }

  /** Everything that waits written as one, until nothing does: a failed write is reported, never thrown. */
  @scala.annotation.tailrec
  private def drain(): Unit = {
    val (gone, builds) = held.modify(w => (w.taken, (w.removed, w.pending.values.toList)))
    if gone.nonEmpty || builds.nonEmpty then
      try write(gone, builds.iterator.flatMap(_())) catch { case scala.util.control.NonFatal(e) => failed(gone, e) }
    if gone.isEmpty && builds.isEmpty then {
      scheduled.set(false)
      // handed over between the take and the flag's reset: this drain goes on, unless another took over
      if !held.get.isEmpty && scheduled.compareAndSet(false, true) then drain()
    } else drain()
  }
}

private[identity] object CoalescedTraceWrites {
  /** How deep the writer's queue is: a drain and the flushes' markers. */
  val Queued = 64
  /** How long [[CoalescedTraceWrites.close]] waits for an interrupted write to end. */
  val CloseWithin: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.Duration(10, "seconds")

  /** Whether the writer still keeps what is handed over: once shut, a drain racing the stop keeps nothing. */
  enum Intake derives CanEqual { case Open, Shut }

  /** The removals and each family's latest hand-over, in hand-over order; `intake` shut: nothing is kept any more. */
  final case class Waiting(removed: Set[StoredFamilyId], pending: scala.collection.immutable.VectorMap[StoredFamilyId, () => IterableOnce[ListingTrace]],
                           intake: Intake) {
    def closed: Boolean = intake == Intake.Shut
    def isEmpty: Boolean = removed.isEmpty && pending.isEmpty
    /** `gone` removed (a pending hand-over of one dropped), then `added` handed over, each replacing its family's. */
    def handed(gone: Set[StoredFamilyId], added: Seq[FamilyTraces]): Waiting = {
      val kept = pending -- gone
      copy(removed = removed ++ gone, pending = added.foldLeft(kept)((p, family) => p.updated(family.family, family.build)))
    }
    /** [[handed]], and whether it was taken: closed, a drain racing the stop keeps nothing, and builds nothing. */
    def handedOver(gone: Set[StoredFamilyId], added: Seq[FamilyTraces]): (Waiting, Boolean) =
      if closed then (this, false) else (handed(gone, added), true)
    /** Nothing waiting: what a drain leaves when it takes everything. */
    def taken: Waiting = copy(removed = Set.empty, pending = scala.collection.immutable.VectorMap.empty)
  }
  object Waiting {
    val Empty: Waiting  = Waiting(Set.empty, scala.collection.immutable.VectorMap.empty, Intake.Open)
    val Closed: Waiting = Empty.copy(intake = Intake.Shut)
  }
}

object MongoIdentityTraceStore {
  val Collection = "identity_traces"
  /** The indexes production builds: the family's, which a replace drops by. The rule, film and blocker indexes that
   *  investigations read by hand exist on the local mirror only (scripts/local-mirror/mirror-indexes.js). */
  val IndexModels: Seq[IndexModel] = Seq(IndexModel(Indexes.ascending("family")))
  /** A trace document's content digest, which a rewrite of an unchanged trace is skipped by. */
  val DigestField = "digest"

  /** How many traces one bulk write carries. */
  val WriteBatch = 1000

  def decode(d: BsonDocument): ListingTrace = {
    def strings(name: String) = BsonFields.stringsOf(d, name)
    def int(name: String)     = Option(d.get(name)).filter(_.isInt32).map(_.asInt32.getValue)
    ListingTrace(ListingKeyBson.decode(d.getDocument("listing")), StoredFamilyId(d.getString("family").getValue), int("film").map(TmdbId(_)),
      d.getString("basis").getValue, strings("rules").map(RuleId(_)), Option(d.get("vetoedBy")).filter(_.isString).map(_.asString.getValue),
      strings("evidence"), int("weighedFilm").map(TmdbId(_)),
      BsonFields.elementsOf(d, "refusals").map { value =>
        val r = value.asDocument
        DecisionTrace.Refusal(r.getString("rule").getValue, r.getString("why").getValue,
          Option(r.get("film")).filter(_.isInt32).map(id => TmdbId(id.asInt32.getValue)), Option(r.get("detail")).filter(_.isString).fold("")(_.asString.getValue))
      }, strings("searched"), strings("candidates"), Option(d.get("blocker")).filter(_.isString).map(_.asString.getValue))
  }

  private[identity] def encode(trace: ListingTrace): BsonDocument = new BsonDocument()
    .append("_id", BsonString(ListingKey.serialised(trace.listing)))
    .append("listing", ListingKeyBson.encode(trace.listing))
    .append("family", BsonString(trace.family.value))
    .append("film", trace.film.fold[BsonValue](BsonNull())(id => BsonInt32(id.value)))
    .append("basis", BsonString(trace.basis))
    .append("rules", BsonArray.fromIterable(trace.rules.map(rule => BsonString(rule.value))))
    .append("vetoedBy", trace.vetoedBy.fold[BsonValue](BsonNull())(BsonString(_)))
    // why: each measure of the listing against `weighedFilm` (its decision's film, else its best candidate), with its weight
    .append("weighedFilm", trace.weighedFilm.fold[BsonValue](BsonNull())(id => BsonInt32(id.value)))
    .append("evidence", BsonArray.fromIterable(trace.evidence.map(BsonString(_))))
    // why not: each rule's refusal of a listing no rule took — its condition, the candidate it weighed, what that said
    .append("refusals", BsonArray.fromIterable(trace.refusals.map(r => new BsonDocument()
      .append("rule", BsonString(r.rule)).append("why", BsonString(r.why))
      .append("film", r.film.fold[BsonValue](BsonNull())(id => BsonInt32(id.value))).append("detail", BsonString(r.detail)))))
    // what it searched and weighed, and what stopped it when it was left with no film
    .append("searched", BsonArray.fromIterable(trace.searched.map(BsonString(_))))
    .append("candidates", BsonArray.fromIterable(trace.candidates.map(BsonString(_))))
    // only an unresolved listing carries a blocker, so the sparse `blocker` index holds just those
    .tap(document => trace.blocker.foreach(blocker => document.append("blocker", BsonString(blocker))))
}
