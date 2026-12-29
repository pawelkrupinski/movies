package tools

import services.identityvenuepages.{VenuePageDetails, VenuePageIndex}, services.lookupfill.{LiveAsks, StoredFirstLookups, StoredTmdbLookups}, services.tmdb.{InMemoryTmdbDocuments, MongoTmdbDocuments, QuestionMemory, ShadowedWritesTmdbDocuments, TmdbDocumentRetention, TmdbDocuments, TmdbKind, TmdbStore}
import models.{CinemaMovie, Country, TmdbId}
import org.bson.BsonDocument
import org.bson.json.{JsonMode, JsonWriterSettings}
import org.mongodb.scala.model.Filters
import org.mongodb.scala.{MongoDatabase, ObservableFuture}
import services.identity.*

import services.identity.measures.*
import services.titles.TitleNormalizer
import services.venuepages.CapturedVenuePages

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.time.Clock
import java.util.concurrent.ConcurrentHashMap
import java.util.zip.{GZIPInputStream, GZIPOutputStream}
import scala.concurrent.Await
import scala.jdk.CollectionConverters.*
import scala.util.Using
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ObservationReads, Pin, ProseWords}

/**
 * What prod's identity model answers its questions from, as a recording captures it beside its corpus
 * (`RecordCorpusFixture`, from the same read-only connection, moments after the corpus): the TMDB store's documents
 * (`tmdb_films`, `tmdb_people`, `tmdb_queries`), the question memory's markers (`identity_question_markers`) and the
 * venue pages (`venue_pages`) of the recorded listings. The worker answers its model from these first and asks TMDB live
 * only on a gap its memory says is due (`WorkerWiring.cutoverLookups`); the live drift check (`scripts.IdentityLiveDrift`)
 * answers its whole resolve through the same composition ([[lookups]]), the recording's live answers standing in for the
 * worker's live asks.
 *
 * Which documents: every one a resolve of the recorded listings reads off prod's store — the model over prod's pins,
 * through [[lookups]] over prod's documents with every live ask refused, so nothing is fetched and nothing written to
 * prod ([[Capturing]]). An answer, and the whole document, are kept apart: a film's answer is a projection of its
 * document (`TmdbKind.answerFields`), and a document the agreement stage alone reads whole (a candidate's cast, its
 * overview) is not captured — the drift check reads the recording's for it ([[wholeRecordsFrom]]), prod's store holding it.
 */
object ProdLookupInputs {

  /** Prod's documents as a resolve read them: each kind's answers and whole documents by id, and the venue pages. */
  final case class Captured(answers: Map[TmdbKind, Map[String, BsonDocument]], whole: Map[TmdbKind, Map[String, BsonDocument]],
                            pages: Seq[BsonDocument]) {
    def render: String = s"${count(answers)} TMDB answer(s), ${count(whole)} whole document(s), ${pages.size} venue page(s)"
    private def count(docs: Map[TmdbKind, Map[String, BsonDocument]]) = docs.values.map(_.size).sum
  }

  def path(root: Path, code: String): Path = root.resolve("corpus").resolve(s"prod-lookups-$code.json.gz")
  /** Where a recording leg writes it: beside its corpus, packed into the same archive. */
  val Root: Path = ProdIdentityInputs.Root

  /** How long the capture may take before the recorder gives up on it: inside the recording step's ten-minute ceiling,
   *  after the corpus read's two, so a slow capture costs the drift check this recording, never the corpus. */
  val ReadTimeout: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.Duration(5, "minutes")

  /** The worker's lookups over `docs` and `pages` (`WorkerWiring.cutoverLookups`): the TMDB store's answers, venue_pages
   *  for a listing's detail, and on a gap the question memory over `docs` deciding whether `live` is asked -- the same
   *  lookups for every ask, so a failed read is remembered as a non-answer (a recording's or the what-if's world). Every store
   *  document a question reads filed with `reads` (the live agreement stage's index: `AgreementWiring.agreementSearchFilings`). */
  def lookups(docs: TmdbDocuments, pages: Seq[BsonDocument], pageReaders: Seq[services.cinemas.common.PageReader], live: IdentityLookups,
              country: Country, clock: Clock, reads: ObservationReads = ObservationReads.Untracked): IdentityLookups = {
    val language = country.language.toLanguageTag
    val details  = new VenuePageLookups(VenuePageDetails.of(pageReaders, new VenuePageIndex(CapturedVenuePages.store(pages)), ObservationReads.Untracked))
    new StoredFirstLookups(new StoredTmdbLookups(new TmdbStore(docs, clock, feed = new services.tmdb.FiledAnswerFeed), language, details, reads), _ => live, clock,
      LiveAsks.remembered(new QuestionMemory(docs, language)))
  }

  /** `held`'s answers ([[lookups]] over a capture), a film's cast and overview read of `recorded` where the capture has only
   *  the film's ANSWER, though prod's store holds the document whole. [[lookups]] alone leaves them unknown: a film it
   *  answers is no gap, so nothing asks the recording. A film prod's store does not answer stays the gap it is. */
  def wholeRecordsFrom(held: IdentityLookups, recorded: IdentityLookups): IdentityLookups = new ForwardingIdentityLookups(held) {
    override def cast(tmdbId: TmdbId): Answer[Option[Seq[String]]]        = orRecorded(tmdbId, held.cast(tmdbId))(recorded.cast(tmdbId))
    override def overview(tmdbId: TmdbId): Answer[Option[ProseWords]]     = orRecorded(tmdbId, held.overview(tmdbId))(recorded.overview(tmdbId))
    private def orRecorded[A](tmdbId: TmdbId, answer: Answer[A])(record: => Answer[A]): Answer[A] =
      if answer.isAnswered || !held.film(tmdbId).isAnswered then answer else record
  }

  /** What prod's model reads of `database` (prod's country database, read-only) to resolve `byCinema` and the listings
   *  of `kept` (prod's kept set, [[ProdRetained]]) it holds beside them. The kept ones count: 2026-11-15, PL "NT Live:
   *  Mizantrop" at sixteen venues took its film through Kino Nowe Horyzonty's and Kinoteka's departed listings, whose
   *  venue pages (year, director) were not captured -- the live drift check's whole resolve read them as bare titles and
   *  called prod's right take drift. */
  def read(database: MongoDatabase, byCinema: Seq[(models.Cinema, Seq[CinemaMovie])], kept: Seq[Listing], country: Country,
           clock: Clock): Captured = {
    val listings = modelInput(byCinema, kept, country)
    capture(new MongoTmdbDocuments(database), venuePages(database, listings.flatMap(_.page).distinct), listings,
      new MongoPinStore(Some(database)).all(), country, clock)
  }

  /** The listings whose lookups the recorder captures: those billed in `byCinema`, and those of `kept` the model holds
   *  beside them ([[ProdRetained.modelInput]]), as the live drift check resolves them. */
  def modelInput(byCinema: Seq[(models.Cinema, Seq[CinemaMovie])], kept: Seq[Listing], country: Country): Seq[Listing] = {
    val normalizer = TitleNormalizer.forCountry(country)
    ProdRetained.modelInput(ModelRead.corpus(byCinema, normalizer), kept, normalizer)
  }

  /** What a resolve of `listings` over `pins` reads of `prod`'s documents through [[lookups]], every live ask refused: the
   *  documents it read, never one it was not asked for, and nothing written to `prod`. */
  def capture(prod: TmdbDocuments, pages: Seq[BsonDocument], listings: Seq[Listing], pins: Seq[Pin], country: Country, clock: Clock): Captured = {
    val docs = new Capturing(prod)
    IdentityResolver.resolve(listings, lookups(docs, pages, enrichersOf(country, clock), Refused, country, clock), TitleNormalizer.forCountry(country),
      ResolveInputs.of(pins))
    docs.captured(pages)
  }

  /** The venue detail enrichers of `country`'s venues: which detail group each venue's pages are filed under. A page is
   *  read from venue_pages alone ([[lookups]]); none is ever fetched ([[NoFetch]]). */
  def enrichersOf(country: Country, clock: Clock): Seq[services.cinemas.common.DetailEnricher] = {
    val catalog = new services.cinemas.CinemaScraperCatalog(NoFetch, new models.VenueClock(clock), clock, TitleNormalizer.forCountry(country))
    country.cities.flatMap(city => catalog.byCity.getOrElse(city, Nil)).flatMap(_.filmPageReader).distinct
  }

  private def venuePages(database: MongoDatabase, pages: Seq[String]): Seq[BsonDocument] =
    pages.grouped(MongoReplies.Default).toSeq.flatMap { batch =>
      Await.result(database.getCollection[BsonDocument](services.venuepages.MongoVenuePageStore.Collection).find(Filters.in("page", batch*))
        .batchSize(MongoReplies.Default).toFuture(), ReadTimeout)
    }

  /** Every live ask refused: a gap stays the gap prod's store holds. */
  private object Refused extends IdentityLookups {
    def hasDetail(listing: Listing): Boolean                       = false
    def detail(listing: Listing): Answer[Option[DetailFacts]]      = Answer.Unknown
    def candidates(query: CandidateQuery): Answer[Seq[Hit]]        = Answer.Unknown
    def film(tmdbId: TmdbId): Answer[Option[Film]]  = Answer.Unknown
  }

  private val NoFetch: HttpFetch = new clients.tools.FailingHttpFetch((_, url) => new IllegalStateException(s"the capture reads venue_pages, never a venue: $url"))

  /** `inner`'s documents, each read once and kept as read — an answer apart from a whole document; a write is kept here
   *  and never reaches `inner` (the question memory marks what the refused live asks left unanswered). */
  final class Capturing(inner: TmdbDocuments) extends ShadowedWritesTmdbDocuments {
    private def perKind[A]       = TmdbKind.perKind(new ConcurrentHashMap[String, A]())
    private val answered         = perKind[Option[BsonDocument]]
    private val wholes           = perKind[Option[BsonDocument]]

    private def through(held: ConcurrentHashMap[String, Option[BsonDocument]], ids: Seq[String])(
        read: Seq[String] => Map[String, BsonDocument]): Map[String, BsonDocument] = {
      val missing = ids.filterNot(held.containsKey)
      if missing.nonEmpty then { val got = read(missing); missing.foreach(id => held.put(id, got.get(id))) }
      ids.flatMap(id => held.get(id).map(id -> _.clone())).toMap
    }
    protected def unwritten(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = through(wholes(kind), ids)(inner.get(kind, _))
    protected def unwrittenAnswers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = through(answered(kind), ids)(inner.answers(kind, _))

    /** What was read of `inner`, with `pages`. */
    def captured(pages: Seq[BsonDocument]): Captured = {
      def found(held: Map[TmdbKind, ConcurrentHashMap[String, Option[BsonDocument]]]) =
        held.map { case (kind, docs) => kind -> docs.asScala.collect { case (id, Some(d)) => id -> d }.toMap }.filter(_._2.nonEmpty)
      Captured(found(answered), found(wholes), pages)
    }
  }

  /** A capture's documents, as prod's store held them, over `inner`, which keeps every write. An ANSWER prod's resolve
   *  read is prod's, whatever is filed over it: a replay's pipeline files the TMDB bodies its recording's tree holds,
   *  asked at another moment than the one prod's store kept (Verify scrape recording 43657707448: the tree's search for
   *  "Dziki" ranked 1184918 first, prod's store 1536001, and the replay rejected the take prod's model made). Any other
   *  answer, and every whole document, is `inner`'s, else projected from the whole document captured — so the question
   *  memory reads the markers it writes, prod's until it writes one. */
  final class Held(captured: Captured, inner: TmdbDocuments & TmdbDocumentRetention = new InMemoryTmdbDocuments)
      extends TmdbDocuments with TmdbDocumentRetention {
    def get(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = {
      val own = inner.get(kind, ids)
      own ++ ids.distinct.filterNot(own.contains).flatMap(id => captured.whole.get(kind).flatMap(_.get(id)).map(id -> _.clone()))
    }
    override def answers(kind: TmdbKind, ids: Seq[String]): Map[String, BsonDocument] = {
      val distinct = ids.distinct
      val prods    = distinct.flatMap(id => captured.answers.get(kind).flatMap(_.get(id)).map(id -> _.clone())).toMap
      prods ++ super.answers(kind, distinct.filterNot(prods.contains))
    }
    def put(kind: TmdbKind, docs: Seq[(String, BsonDocument)]): Unit = inner.put(kind, docs)
    def fetchedBefore(kind: TmdbKind, cutoff: Long): Seq[(String, Long)] = inner.fetchedBefore(kind, cutoff)
    def deleteIfStill(kind: TmdbKind, stamped: Seq[(String, Long)]): Int = inner.deleteIfStill(kind, stamped)
  }

  private val Exact = JsonWriterSettings.builder().outputMode(JsonMode.EXTENDED).build()

  /** Writes the capture under `root`; the path written. */
  def write(root: Path, code: String, captured: Captured): Path = {
    val file = path(root, code)
    Files.createDirectories(file.getParent)
    def byKind(docs: Map[TmdbKind, Map[String, BsonDocument]]) = {
      val all = new BsonDocument()
      docs.toSeq.sortBy(_._1.collection).foreach { case (kind, byId) =>
        val ofKind = new BsonDocument()
        byId.toSeq.sortBy(_._1).foreach { case (id, d) => ofKind.append(id, d) }
        all.append(kind.collection, ofKind)
      }
      all
    }
    val doc = new BsonDocument("answers", byKind(captured.answers)).append("whole", byKind(captured.whole))
      .append("pages", new org.bson.BsonArray(captured.pages.asJava))
    Using.resource(new GZIPOutputStream(Files.newOutputStream(file)))(_.write(doc.toJson(Exact).getBytes(StandardCharsets.UTF_8)))
    file
  }

  /** What a recording laid out at `root` captured of prod's lookups; None for one recorded before it did. */
  def readFrom(root: Path, code: String): Option[Captured] = Option(path(root, code)).filter(Files.exists(_)).map { file =>
    val doc = Using.resource(new GZIPInputStream(Files.newInputStream(file)))(in => BsonDocument.parse(new String(in.readAllBytes(), StandardCharsets.UTF_8)))
    def byKind(all: BsonDocument) = TmdbKind.values.toSeq.filter(kind => all.containsKey(kind.collection)).map { kind =>
      val ofKind = all.getDocument(kind.collection)
      kind -> ofKind.keySet.asScala.toSeq.map(id => id -> ofKind.getDocument(id)).toMap
    }.toMap
    Captured(byKind(doc.getDocument("answers")), byKind(doc.getDocument("whole")), doc.getArray("pages").getValues.asScala.toSeq.map(_.asDocument))
  }
}
