package integration

import models.TmdbId
import java.util.concurrent.atomic.AtomicReference
import services.lookupfill.{StoredTmdbLookups, TmdbIdentityLookups, TmdbNormalizer}, services.tmdb.{InMemoryTmdbDocuments, TmdbStore}
import services.identity.*

import services.identity.measures.*
import tools.{HttpFetch, ReplyTap, StringMemberDecorator}
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, ObservationReads, PopularityBucket}

/**
 * The normalized TMDB store against the recorded answers: every question a resolve asked is
 * answered again from documents the normalizer parsed as those same responses were fetched through
 * it, and must be the answer the recorded responses gave — popularity reduced to its bucket, and a
 * hit's own title/year only where its film holds no record (the resolver reads the record over it).
 * The store holds ONE popularity per film, the last response's; responses recorded at different
 * times carry different ones, so a hit's stored bucket matches when any recorded answer gave that
 * film that bucket.
 */
object StoredLookupsEquivalence {
  final case class Result(questions: Int, films: Int, mismatches: Seq[String], stored: IdentityLookups)

  /** `fetch` whose recording MISSES fail as what they are, a request never recorded: a transient
   *  failure, which normalizes to nothing (a gap), where a real 404 or empty answer is an answer. A
   *  miss is one counted in `misses` now (answered 404 by the hard clusters' replay, `{}` by the full
   *  corpora's `GapLeaf`) or one the replay ever NAMED in `missed` — the full corpora's cache remembers
   *  a leaf's `{}` and serves it again uncounted, so a request the resolve met as a gap comes back here
   *  as an empty body. The recorded side read each of them as `Unknown`. */
  private final class MissAsGap(fetch: HttpFetch, misses: () => Long, missed: () => Seq[String]) extends StringMemberDecorator(fetch) {
    private val named = new AtomicReference[(Long, Set[String])]((-1L, Set.empty[String]))
    private def everMissed(method: String, url: String): Boolean = {
      val now = misses()
      if named.get._1 != now then named.set((now, missed().toSet))
      named.get._2(s"$method $url")
    }
    private def read[A](method: String, url: String)(call: => A): A = {
      if everMissed(method, url) then throw new java.io.IOException("not recorded")
      val before  = misses()
      val outcome = scala.util.Try(call)
      if misses() != before then throw new java.io.IOException("not recorded")
      outcome.get
    }
    override def get(url: String): String                              = read("GET", url)(fetch.get(url))
    override def get(url: String, headers: Map[String, String]): String = read("GET", url)(fetch.get(url, headers))
    override def getBytes(url: String): Array[Byte]                   = read("BYTES", url)(fetch.getBytes(url))
    override def post(url: String, body: String, contentType: String): String = read("POST", url)(fetch.post(url, body, contentType))
  }

  def check(fetch: HttpFetch, misses: () => Long, missed: () => Seq[String], language: java.util.Locale, details: IdentityLookups,
            asked: (Map[CandidateQuery, Answer[Seq[Hit]]], Map[TmdbId, Answer[Option[Film]]])): Result = {
    val (queries, films) = asked
    val store   = new TmdbStore(new InMemoryTmdbDocuments, java.time.Clock.fixed(java.time.Instant.EPOCH, java.time.ZoneOffset.UTC), feed = new services.tmdb.FiledAnswerFeed)
    val through = new ReplyTap(new MissAsGap(fetch, misses, missed), new TmdbNormalizer(store, bodies = new _root_.tools.JsonBodies))
    val filling = new TmdbIdentityLookups(new clients.HttpTmdbClient(through, apiKey = Some(settings.TmdbApiKey(IdentityShadow.StubTmdbKey)),
      language = language, bodies = new _root_.tools.JsonBodies), new services.enrichment.ImdbClient(through), Nil)
    queries.keys.toSeq.sorted.foreach(filling.candidates)
    films.keys.toSeq.sorted.foreach(filling.film)

    val stored  = new StoredTmdbLookups(store, language.toLanguageTag, details, new ObservationReads)
    stored.prefetch(queries.keys, films.keys, Nil)
    val recorded = films.collect { case (id, Answer.Known(Some(_))) => id }.toSet

    val bucketsSeen = queries.values.toSeq.collect { case Answer.Known(hits) => hits }.flatten
      .groupMap(_.tmdbId)(h => PopularityBucket.of(h.popularity)).view.mapValues(_.toSet).toMap
    def sameHit(want: Hit, got: Hit) = want.tmdbId == got.tmdbId && (recorded(want.tmdbId) ||
      (want.title, want.originalTitle, want.year) == (got.title, got.originalTitle, got.year) &&
        bucketsSeen.getOrElse(want.tmdbId, Set.empty)(PopularityBucket.of(got.popularity)))
    val queryMismatches = queries.toSeq.sortBy(_._1).flatMap { case (q, expected) =>
      (expected, stored.candidates(q)) match {
        case (Answer.Known(a), Answer.Known(b)) if a.size == b.size && a.lazyZip(b).forall(sameHit) => None
        case (Answer.Unknown, Answer.Unknown)                                       => None
        case (a, b) => Some(s"${q.sortKey}: recorded ${render(a)} vs stored ${render(b)}")
      }
    }
    val filmMismatches = films.toSeq.sortBy(_._1).flatMap { case (id, expected) =>
      val want = expected match { case Answer.Known(f) => Answer.Known(f.map(r => r.copy(popularity = r.popularity.map(PopularityBucket.rounded)))); case u => u }
      Option.when(want != stored.film(TmdbId(id.value)))(s"film $id: recorded $want vs stored ${stored.film(TmdbId(id.value))}")
    }
    Result(queries.size, films.size, queryMismatches ++ filmMismatches, stored)
  }

  private def render(a: Answer[Seq[Hit]]): String = a match {
    case Answer.Known(hits) => hits.take(4).map(h => s"${h.tmdbId}:${h.title}:${h.year.fold("")(_.toString)}:p${PopularityBucket.of(h.popularity)}").mkString("[", ", ", if hits.size > 4 then ", …]" else "]")
    case Answer.Unknown     => "Unknown"
    case Answer.Failed      => "Failed"
  }
}
