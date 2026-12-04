package services.tmdb

import java.time.Clock
import java.util.concurrent.atomic.AtomicReference

import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*

import org.bson.{BsonDocument, BsonInt32, BsonInt64, BsonString}
import org.mongodb.scala.bson.BsonArray
import services.identity.*
import services.identity.agreement.{AnswerFeed, FamilyAnswers, Showing, SourceHit, SourceRecord}
import services.identity.vocabulary.VoterFamily
import services.identity.vocabulary.toAnswer
import services.identity.vocabulary.{Answer, BsonFields, CandidateQuery, Dependency, Question, ScreeningDays}

/**
 * What the other film database FAMILIES answered ([[VoterFamily]]): each one's title and person searches' films and
 * its records of films, filed once fetched and read from here — a document not filed yet is a gap ([[Answer.Unknown]])
 * the agreement fill asks, never "no film". Kept long: a search's films are asked again only after
 * [[QuestionPolicies.FamilySearchAge]], a record after [[QuestionPolicies.FamilyRecordAge]] (a released film's year,
 * credits and running time do not move), and the stale answer is read meanwhile. One document per question, under
 * `<family>|title|<text>`, `<family>|director|<name>` and `<family>|record|<id>`; and a venue's programme on the
 * family's site under `<family>|showing|<venue>`, asked again after [[QuestionPolicies.FamilyShowingAge]] — a programme
 * moves daily.
 */
final class FamilyAnswerStore(docs: TmdbDocuments, clock: Clock, feed: AnswerFeed = new FiledAnswerFeed)
    extends services.identity.agreement.AnswerChanges {
  import FamilyAnswerStore._

  /** The agreement stage this store's [[changes]] follow ([[follow]]): none until a stage's wiring says. Set there, after
   *  the stage is built -- the stage reads this store (its version, its `fileSearch`), so it cannot be a constructor
   *  parameter -- and read on every filing thread: one value, so a filing sees one whole stage, never half of two. */
  private val stage = new AtomicReference(Followed.NoStage)

  /** The agreement's view of the feed ([[agreementKeyOf]]): every answer this store files, every other one an agreement
   *  question names that is published there, and the TMDB store's filing of a find or a record the stage waits on, or of
   *  a record a kept verdict read, under the id the stage reads it by; and of any TMDB document a search a kept verdict
   *  or the last apply read read -- its root, a hit's film, a person, a suggestion's find -- or a search filed itself
   *  ([[fileSearch]]), under each such search's own id ([[filingIds]]) — the stage's verdicts hold while its version
   *  does not move. */
  val changes: AnswerFeed.View = feed.view { key =>
    val followed = stage.get
    filingIds(agreementKeyOf(key, followed.awaited, followed.read), searchFilingsOf(key, followed.reading, followed.read))
  }
  /** How many agreement answers were filed since this store was made. */
  def version: Long = changes.version

  /** Follow the agreement stage `followed` describes: its waits, its kept verdicts' reads and its searches' index decide
   *  which TMDB filings move [[changes]], asked on the filing thread. Set by the stage's wiring: once in a worker, anew with each stage a replay makes. */
  def follow(followed: Followed): Unit = stage.set(followed)

  /** Announces a filing under `id` that another store made: counted only when an agreement question names `id`. */
  def noteFiled(id: String): Unit = feed.publish(id)

  /** Files the search `query` itself, under its own id ([[Dependency.searchId]]): what its documents held before the
   *  stage's index knew it is unknown -- a search a restart's stored receipts name, its predecessor's last filings never
   *  read ([[services.identity.agreement.SearchFilings.primed]]). No TMDB document's key: the model hears nothing. */
  def fileSearch(query: CandidateQuery): Unit = feed.publish(Dependency.searchId(query))

  /** The questions filed after `version`, or `None` once filings that old are no longer kept. */
  def changedSince(version: Long): Option[Set[String]] = changes.changedSince(version)

  /** `family`'s answers, as the agreement reads them. */
  def answers(of: VoterFamily): FamilyAnswers = new FamilyAnswers {
    val family: VoterFamily = of
    def titled(text: String): Answer[Seq[SourceHit]]     = hits(titleId(family, text))
    def directedBy(name: String): Answer[Seq[SourceHit]] = hits(directorId(family, name))
    def record(id: String): Answer[Option[SourceRecord]] =
      document(recordId(family, id)).map(recordOf).toAnswer
    override def showing(venue: String): Answer[Seq[Showing]] =
      document(showingId(family, venue)).map(showingsOf).toAnswer
    override def fresh(question: String): Boolean = !wanted(questionId(family, question))
  }

  def fileTitled(family: VoterFamily, text: String, found: Seq[SourceHit]): Unit     = put(titleId(family, text), hitsDoc(found))
  def fileDirected(family: VoterFamily, name: String, found: Seq[SourceHit]): Unit   = put(directorId(family, name), hitsDoc(found))
  def fileRecord(family: VoterFamily, id: String, found: Option[SourceRecord]): Unit = put(recordId(family, id), recordDoc(found))
  def fileShowing(family: VoterFamily, venue: String, found: Seq[Showing]): Unit     = put(showingId(family, venue), showingsDoc(found))

  /** Is the question's answer missing, or older than its kind keeps it (the policy's `FamilySearchAge`, `FamilyRecordAge`,
   *  `FamilyShowingAge`)? */
  def wanted(id: String): Boolean = document(id).forall(TmdbStore.olderThan(_, ageOf(id), clock))

  private def hits(id: String): Answer[Seq[SourceHit]] =
    document(id).map(hitsOf).toAnswer
  // Read as an answer: kept by the worker's document cache (`CachedTmdbDocuments`) until a filing replaces it — a whole-
  // document `get` asks Mongo each time, and the stage checks each waiting cluster's questions on every projection.
  private[services] def document(id: String): Option[BsonDocument] = docs.answers(TmdbKind.Family, Seq(id)).get(id)
  /** Files `d` under `id`, stamped and published as every answer is: what [[PosterAnswerStore]] files the posters' hashes
   *  by, so one version and one [[changedSince]] cover everything the agreement reads. */
  private[services] def put(id: String, d: BsonDocument): Unit = {
    docs.put(TmdbKind.Family, Seq(id -> d.append(TmdbStore.FetchedAt, BsonInt64(clock.millis()))))
    feed.publish(id)
  }
}

object FamilyAnswerStore {
  /** What an agreement stage says of a TMDB filing ([[follow]]): `awaited`, the finds and records it waits on
   *  ([[services.identity.agreement.AgreementStage.wanted]]); `read`, the records and searches a verdict it keeps, or its
   *  last apply, read, by the ids its receipts file them as ([[services.identity.agreement.AgreementStage.reads]]);
   *  `reading`, the searches whose asks read a TMDB store document (its index, [[SearchFilings.searchesReading]]). */
  final case class Followed(awaited: Question => Boolean, read: String => Boolean, reading: String => Set[CandidateQuery])
  object Followed {
    /** No stage: no TMDB filing moves [[changes]]. */
    val NoStage: Followed = Followed(_ => false, _ => false, _ => Set.empty)
  }

  private val FindPrefix = TmdbStore.keyOf(TmdbKind.Query, TmdbStore.findId(""))
  private val FilmPrefix = TmdbStore.keyOf(TmdbKind.Film, "")
  private val QueryPrefix = TmdbStore.keyOf(TmdbKind.Query, "")

  /** The searches a filing `key` files once each search has its own id (docs/design/search-filing-ids.md, 2.2): those
   *  whose asks read the TMDB store's document (`reading`: the stage's index, [[SearchFilings.searchesReading]]) —
   *  its root, a film hit, a person, a suggestion's find below it — that a kept verdict or the last apply's takes read
   *  (`read`, by each search's own id: [[Dependency.searchId]]); and a search filed itself, by its id ([[fileSearch]]).
   *  A find or a film's filing can name both its own question ([[agreementKeyOf]]) and searches. */
  private def searchFilingsOf(key: String, reading: String => Set[CandidateQuery], read: String => Boolean): Set[CandidateQuery] =
    (if (TmdbStore.isKey(key)) reading(key) else Dependency.searchOf(key).toSet).filter(query => read(Dependency.searchId(query)))

  /** A filing's agreement id (`own`, [[agreementKeyOf]]), and the own id of each search it files that a kept verdict or
   *  the last apply read (`searches`, [[searchFilingsOf]]): a hit's film or a person below a search moves what the
   *  search answers though its root never moved (prod, 2026-12-01/02: five receipts, a person or a hit filed). */
  def filingIds(own: Option[String], searches: Set[CandidateQuery]): List[String] =
    (own.iterator ++ searches.iterator.map(Dependency.searchId)).distinct.toList

  /** The id the agreement reads a filing `key` under, or None for one it does not read: a key an agreement question names
   *  as itself; the TMDB store's find of an IMDb id (`tmdb_queries:find|<imdbId>`) as `find|<imdbId>` and its film record
   *  (`tmdb_films:<id>`) as `tmdb|record|<id>` ([[Question.id]]) — only while `awaited` says the stage waits on that
   *  question, or `read` says a kept verdict or the last apply's takes read it: a take-up files thousands of records, and each counted
   *  would move the stage's version for nothing. A search's documents are no question's: each search that read one is
   *  filed by its own id ([[searchFilingsOf]]). */
  def agreementKeyOf(key: String, awaited: Question => Boolean, read: String => Boolean = _ => false): Option[String] =
    if (key.startsWith(FindPrefix)) Some(Question.Find(key.substring(FindPrefix.length))).filter(q => awaited(q) || q.id.exists(read)).flatMap(_.id)
    else if (key.startsWith(FilmPrefix))
      key.substring(FilmPrefix.length).toIntOption.map(Question.Record(_)).filter(q => awaited(q) || q.id.exists(read)).flatMap(_.id)
    else if (key.startsWith(QueryPrefix)) None
    else AnswerFeed.agreementKeys(key)

  /** How long the answer filed under `id` is read before it is asked again, as [[QuestionPolicies]] sets it for the
   *  question's kind. */
  def ageOf(id: String): FiniteDuration =
    if (id.contains("|record|")) QuestionPolicies.FamilyRecordAge
    else if (id.contains("|showing|")) QuestionPolicies.FamilyShowingAge
    else QuestionPolicies.FamilySearchAge

  def titleId(family: VoterFamily, text: String): String    = s"${family.label}|title|$text"
  def directorId(family: VoterFamily, name: String): String = s"${family.label}|director|$name"
  def recordId(family: VoterFamily, id: String): String     = s"${family.label}|record|$id"
  def showingId(family: VoterFamily, venue: String): String = s"${family.label}|showing|$venue"
  /** The document id of `question` as the agreement names it (`title|<text>`, `director|<name>`, `record|<id>`). */
  def questionId(family: VoterFamily, question: String): String = s"${family.label}|$question"

  private def hitsDoc(found: Seq[SourceHit]): BsonDocument =
    new BsonDocument("hits", BsonArray.fromIterable(found.map { hit =>
      val d = new BsonDocument("id", BsonString(hit.id)).append("title", BsonString(hit.title))
      hit.originalTitle.foreach(t => d.append("originalTitle", BsonString(t)))
      hit.year.foreach(y => d.append("year", BsonInt32(y)))
      d
    }))
  private def hitsOf(d: BsonDocument): Seq[SourceHit] =
    BsonFields.documentsOf(d, "hits").map { h =>
      SourceHit(h.getString("id").getValue, h.getString("title").getValue, Option(h.get("originalTitle")).map(_.asString.getValue),
        Option(h.get("year")).map(_.asInt32.getValue))
    }

  /** A programme as two parallel arrays — each film's id, and its days as epoch days — the fields the join reads. */
  private def showingsDoc(found: Seq[Showing]): BsonDocument =
    new BsonDocument("films", BsonArray.fromIterable(found.map(showing => BsonString(showing.film))))
      .append("days", BsonArray.fromIterable(found.map(showing => BsonArray.fromIterable(showing.days.days.map(day => BsonInt32(day.toEpochDay.toInt))))))
  private def showingsOf(d: BsonDocument): Seq[Showing] =
    BsonFields.elementsOf(d, "films").zip(d.getArray("days").getValues.asScala).map { case (film, days) =>
      Showing(film.asString.getValue, ScreeningDays.of(days.asArray.getValues.asScala.map(day => java.time.LocalDate.ofEpochDay(day.asInt32.getValue.toLong))))
    }

  private def recordDoc(found: Option[SourceRecord]): BsonDocument = found.fold(new BsonDocument("record", org.bson.BsonNull()))(r =>
    new BsonDocument("record", IdentityAnswerBson.film(Some(r.film)))
      .append("crossIds", new BsonDocument(r.crossIds.toSeq.sortBy(_._1).map { case (k, v) => new org.bson.BsonElement(k, BsonString(v)) }.asJava)))
  private def recordOf(d: BsonDocument): Option[SourceRecord] =
    Option(d.get("record")).flatMap(IdentityAnswerBson.filmOf).map(film => SourceRecord(film,
      Option(d.get("crossIds")).filter(_.isDocument).fold(Map.empty[String, String])(_.asDocument.asScala.map { case (k, v) => k -> v.asString.getValue }.toMap)))
}
