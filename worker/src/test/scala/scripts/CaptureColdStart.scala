package scripts

import org.bson.BsonDocument
import services.identity.{TakeFlips, WhatIfResolve}
import services.tmdb.{InMemoryTmdbDocuments, TmdbDocuments, TmdbKind}
import tools.UnmatchedClusters
import tools.UnmatchedClusters.{Capture, Outcome}

import java.util.concurrent.ConcurrentHashMap
import scala.jdk.CollectionConverters.*

/**
 * A capture's COLD START (the owner, 2026-12-04: the in-between values a listing is served while answers settle must not
 * change): the agreement stage applied to the capture's clusters as a worker booting with nothing kept applies it,
 * every family, poster and catalogue answer arriving only once an apply has asked for it, until an apply asks for
 * nothing more. Each apply's served films are recorded ([[TakeFlips]]), and [[files]] says what the one rule
 * ([[TakeFlips.unsteady]]) and the served-none series ([[TakeFlips.servedNone]]) make of them -- the rows
 * `scripts/identity_what_if_transient.py` judges, which `UnmatchedClustersRatchet --transient` writes for the takes check
 * and `scripts/identity-measure` reads.
 */
object CaptureColdStart {

  /** The capture's family answers, each visible only after an apply asked for it and [[arrive]] let it in. */
  final class ArrivingAnswers(captured: Map[String, BsonDocument]) extends TmdbDocuments {
    private val visible = new InMemoryTmdbDocuments
    private val asked   = ConcurrentHashMap.newKeySet[String]()

    def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = {
      val found = visible.get(kind, ids)
      if kind == TmdbKind.Family then ids.filterNot(found.contains).filter(captured.contains).foreach(id => { asked.add(id); () })
      found
    }

    def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit = visible.put(kind, docs)

    /** Lets in the answers asked for since the last call: whether there were any. */
    def arrive(): Boolean = {
      val ids = asked.asScala.toSeq
      ids.foreach(asked.remove)
      visible.put(TmdbKind.Family, ids.map(id => id -> captured(id)))
      ids.nonEmpty
    }
  }

  /** `capture` replayed as a cold start: the settled outcome and every apply's served films. */
  def settle(capture: Capture, rounds: Int = 60): (Outcome, TakeFlips) = {
    val answers = new ArrivingAnswers(capture.families)
    val applies = new TakeFlips
    val byKey   = capture.listings.map(l => l.key -> l).toMap
    def record(outcome: Outcome): Outcome = {
      applies.record(s"apply ${applies.recorded + 1}", WhatIfResolve.served(outcome.agreed), _ => false)
      outcome
    }
    def applied(outcome: Outcome, round: Int): Outcome =
      if round < rounds && answers.arrive() then applied(record(outcome.copy(agreed = outcome.stage.apply(outcome.model, byKey.get, (round + 1).toLong))), round + 1)
      else outcome
    val settled = applied(record(UnmatchedClusters.replay(capture, documents = Some(answers))), 1)
    (settled, applies)
  }

  /** `transient` rows of one country's cold start, as `ratchet-transient.tsv` holds them (kind, country, key or apply,
   *  value, the listing's takes): each apply's listings served no film where the settled take has one, then each listing
   *  whose served film changed more than once. */
  def files(capture: Capture, settled: Outcome, applies: TakeFlips): Seq[Seq[String]] = {
    val cc = capture.country.code
    val (none, unsteady) = WhatIfResolve.transientRows(applies, settled.agreed, capture.listings.map(_.key))
    none.map(row => Seq("none", cc, row(0), row(1), "")) ++ unsteady.map(row => Seq("unsteady", cc, row(0), row(1), row(2)))
  }

  val Header: String = "kind\tcountry\tkey\tvalue\ttakes"
}
