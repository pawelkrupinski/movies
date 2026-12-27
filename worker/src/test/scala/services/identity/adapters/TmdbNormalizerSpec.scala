package services.identity

package adapters

import models.TmdbId
import services.lookupfill.TmdbNormalizer
import services.tmdb.{InMemoryTmdbDocuments, TmdbStore}
import clients.tools.ConstantHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ReplyTap

class TmdbNormalizerSpec extends AnyFlatSpec with Matchers {

  // The normalizer hands a film response's parse to the client on the same thread (`JsonBodies`). A
  // pipeline read (`details`, `fullDetails`) that parsed the body itself never took it, and the parse —
  // a whole cast and crew — stayed on the thread until its next normalized response: on each of the
  // prefetch's 64 threads and every enrichment thread.
  "a film response the pipeline reads" should "leave no parse behind on its thread" in {
    val bodies  = new tools.JsonBodies
    val fetch   = new ConstantHttpFetch("""{"id":7,"title":"Lalka","credits":{"crew":[],"cast":[]},"alternative_titles":{"titles":[]}}""")
    val store  = new TmdbStore(new InMemoryTmdbDocuments, java.time.Clock.fixed(java.time.Instant.parse("2026-09-26T10:00:00Z"), java.time.ZoneOffset.UTC), feed = new services.tmdb.FiledAnswerFeed)
    val client = new clients.HttpTmdbClient(new ReplyTap(fetch, new TmdbNormalizer(store, bodies)),
      apiKey = Some(settings.TmdbApiKey("k")), bodies = bodies)
    client.details(TmdbId(7)) shouldBe defined
    bodies.retained shouldBe false
    client.fullDetails(TmdbId(7)) shouldBe defined
    bodies.retained shouldBe false
  }
}
