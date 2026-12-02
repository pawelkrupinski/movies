package integration

import models.Country
import org.bson.BsonDocument
import org.mongodb.scala.{MongoDatabase, ObservableFuture}
import services.identity.{AskedSearches, IdentityResolver, MirrorWorld, RefusingLookups, ResolveInputs, WhatIfAnswers, WhatIfResolve}
import services.identity.agreement.{AgreementStage, AgreementStageComposition, InMemoryAgreementKeys, InMemoryAgreementVerdicts, SearchFilingShadow}
import services.identity.measures.{Listing, Resolution}
import services.identity.vocabulary.{CandidateQuery, ObservationReads}
import services.identity.vocabulary.toAnswer
import services.titles.TitleNormalizer
import services.tmdb.{FamilyAnswerStore, FiledAnswerFeed, InMemoryTmdbDocuments, TmdbDocuments, TmdbKind, TmdbStore}

import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.Await
import scala.concurrent.duration.*

/**
 * The live agreement stage as the worker builds it, over a country's LOCAL prod mirror world (`MirrorWorld`, read-only):
 * the model's whole resolution of its listings, prod's kept verdicts, the family answers, the stage budgeted, and -- when
 * `shadowed` -- its TMDB searches asked into the shadow's index ([[SearchFilingShadow]]) and every filing on `feed`
 * handed to it as the worker's wiring does (`AgreementWiring`). What `AgreementSearchFilingCost` measures and
 * `AgreementSearchFilingReplay` replays history through.
 */
final class ShadowedAgreementStage(db: MongoDatabase, country: Country, world: MirrorWorld.Moment, shadowed: Boolean) {
  val normalizer: TitleNormalizer = TitleNormalizer.forCountry(country)
  private val mirror = new WhatIfAnswers.Memoised(world.documents, WhatIfResolve.Pause)
  mirror.warm(TmdbKind.Family, Await.result(db.getCollection[BsonDocument](TmdbKind.Family.collection).find()
    .projection(new BsonDocument("_id", new org.bson.BsonInt32(1))).batchSize(tools.MongoReplies.Default).toFuture(), 5.minutes)
    .map(_.getString("_id").getValue))
  /** The world's documents, every write kept in memory over them. */
  val docs: TmdbDocuments          = new WhatIfAnswers.Layered(mirror, new InMemoryTmdbDocuments)
  /** `kind`'s document `id` as `d` from now: a write of the world (a replayed answer), read wherever the world is -- the
   *  layer's own writes lie under the mirror's documents. Kept in memory, the mirror never written. */
  def rewrite(kind: TmdbKind, id: String, d: BsonDocument): Unit = mirror.put(kind, Seq(id -> d))
  val feed: FiledAnswerFeed        = new FiledAnswerFeed
  val families: FamilyAnswerStore  = new FamilyAnswerStore(docs, world.clock, feed)
  private val enrichers            = tools.ProdLookupInputs.enrichersOf(country, world.clock)
  private val modelReads           = tools.ProdLookupInputs.lookups(docs, world.pages, enrichers, RefusingLookups, country, world.clock)
  private val resolving            = tools.Stopwatch.start()
  val resolution: Resolution       = IdentityResolver.resolve(world.listings, new tools.MemoLookups(modelReads), normalizer,
    ResolveInputs.of(new services.identity.MongoPinStore(Some(db)).all()))
  val resolvedSeconds: Double      = resolving.seconds
  val verdicts                     = new InMemoryAgreementVerdicts
  locally {
    val prod = tools.ProdMirror.open("mongodb://127.0.0.1:28017/?directConnection=true", country)
    try verdicts.replace(Set.empty, prod.verdicts()) finally prod.close()
  }
  val reached, missed              = new AtomicInteger
  /** Each miss: the receipt, its search and the version it was checked at. */
  val misses                       = new java.util.concurrent.ConcurrentLinkedQueue[(String, CandidateQuery, Long)]()
  val reads                        = new ObservationReads
  private val tracked              = tools.ProdLookupInputs.lookups(docs, world.pages, enrichers, RefusingLookups, country, world.clock, reads)
  private val stored               = if (shadowed) new AskedSearches(tracked, reads) else modelReads
  val shadow: SearchFilingShadow   = new SearchFilingShadow(reads, query => { val _ = stored.candidates(query) }, families.fileSearch,
    new SearchFilingShadow.Sink {
      def reached(): Unit = { val _ = ShadowedAgreementStage.this.reached.incrementAndGet() }
      def missed(receipt: String, query: CandidateQuery, at: Long): Unit = {
        ShadowedAgreementStage.this.missed.incrementAndGet(); misses.add((receipt, query, at)); ()
      }
    })
  private val tmdbStore            = new TmdbStore(docs, world.clock)
  val stage: AgreementStage = AgreementStageComposition(AgreementStageComposition.Sources(
    families = tools.UnmatchedClusters.familiesOf(country).map(family => family -> families.answers(family)).toMap,
    venuePages = modelReads, tmdb = stored, tmdbOf = imdb => tmdbStore.foundFirst(imdb).toAnswer, stored = verdicts, clock = world.clock,
    normalizer = normalizer, identities = modules.wiring.AgreementWiring.identities(country.code),
    listedOn = modules.wiring.AgreementWiring.listedOn(country.code),
    changes = if (shadowed) shadow.over(families.changes) else families.changes,
    posters = new services.agreementasks.PosterAnswerStore(families, world.clock),
    catalogue = new services.agreementasks.CatalogueAnswerStore(families, world.clock, tools.UnmatchedClusters.CataloguePages),
    attempted = _ => false, givenUp = _ => true, attemptsMarked = Some(() => 0L), keys = new InMemoryAgreementKeys),
    AgreementStageComposition.Effects())
  families.readBy(stage.reads)
  if (shadowed) families.searchFiledBy(shadow.filing(FamilyAnswerStore.searchFilingsOf(_, _, stage.reads)))
  families.awaitedBy(question => stage.wanted.contains(question))
  val byKey: Map[models.ListingKey, Listing] = world.listings.map(listing => listing.key -> listing).toMap

  /** One apply of `model` at the answers' version now. */
  def apply(model: Resolution = resolution): Unit = { val _ = stage.apply(model, byKey.get, families.version) }

  /** Applied until its backlog is read (at most `limit` applies): how many. */
  def settled(limit: Int = 500): Int = {
    var applies = 0
    while ({ apply(); applies += 1; stage.backlog && applies < limit }) ()
    applies
  }
}
