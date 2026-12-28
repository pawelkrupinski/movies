package integration

import models.{ImdbId, TmdbId}
import services.agreementasks.PosterAnswerStore, services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, TmdbKind}
import services.identity.*
import services.identity.measures.Listing

import services.identity.agreement.FamilyAnswers
import services.identity.vocabulary.VoterFamily
import tools.*

import java.nio.file.Path
import scala.jdk.CollectionConverters.*
import scala.util.Try
import services.identity.vocabulary.{Answer, Question}

/**
 * Records [[UnmatchedClusters]]' fixture for one country: the clusters the resolver leaves with no film over its recorded
 * full corpus, and the model's decisions on them, and every answer the agreement stage read for them — TMDB's from the
 * recording (its gaps asked live with `KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY`), the families' from prod's filed answers
 * (`--family-seed`: `<db>.jsonl` exports of `identity_family_answers`), else the signal-combination experiment's answer
 * cache (`--agreement-cache`), else live; and the venue and TMDB posters' hashes, of the images `--poster-cache` keeps
 * else downloaded live ([[CachedPosters]]). A re-capture after a change that asks new questions answers them the same way.
 * `scripts.IdentityCapture` (`scripts/identity-capture.sh`) runs it, one JVM a country:
 *
 * {{{
 *   java -cp <it classpath> integration.UnmatchedClustersCapture uk --out test/resources/fixtures/identity-unmatched \
 *     --corpus-dir <dir> --agreement-cache <dir> [--fixtures <dir>] [--family-seed <dir>] [--poster-cache <dir>]
 * }}}
 *
 * `MONGODB_URI` (and `MONGODB_DB`) name the throwaway Mongo the corpus is seeded into. A capture that read venue pages the
 * recorded tree lacks says "capture again" — the next run answers them from the pages it kept.
 *
 * Exit: 0 written, and replayed to exactly what was captured; 1 not — no corpus, a recording whose venue-detail reads
 * were refused (nothing is written then: the checked-in capture stands), a capture that does not replay; 2 usage.
 */
object UnmatchedClustersCapture {

  import IdentityShadow.*

  val commandLine: CommandLine = CommandLine("UnmatchedClustersCapture",
    "Captures one country's unmatched clusters and every answer the agreement stage reads for them.",
    CommandLine.Value("out", "dir", "where <cc>.json.gz is written (required)"),
    CommandLine.Value("corpus-dir", "dir", "the directory holding cinema-scrapes-<cc>.json.gz (required)"),
    CommandLine.Value("agreement-cache", "dir", "the families' answer cache, <host>/<sha256 of \"METHOD url body\"> (required)"),
    CommandLine.Value("fixtures", "dir", "the directory holding enrichment-<cc>/ (default: KINOWO_FIXTURE_ROOT, else the repository's)"),
    CommandLine.Value("family-seed", "dir", "prod's identity_family_answers as <db>.jsonl, filed before any family is asked"),
    CommandLine.Value("poster-cache", "dir", "the posters kept between runs (default: KINOWO_IDENTITY_POSTER_CACHE, else target/identity-posters)"))
    .withPositionals(CommandLine.Positional("country", "the country captured (required)"))

  /** The one country a capture or a fill works on, or the tool stops. */
  def countryOf(arguments: CommandLine.Arguments): models.Country = {
    val code = arguments.positional("country").getOrElse(arguments.fail("a country code is required"))
    models.Country.byCode(code).getOrElse(arguments.fail(s"no country $code (one of ${models.Country.all.map(_.code).mkString(", ")})"))
  }

  /** A capture that cannot stand: why, said whole. */
  final class Refused(why: String) extends RuntimeException(why)
  def check(holds: Boolean, why: => String): Unit = if !holds then throw new Refused(why)

  def main(args: Array[String]): Unit = {
    val arguments     = commandLine.parseOrExit(args)
    val country       = countryOf(arguments)
    val out           = arguments.requiredPath("out")
    val corpusDir     = arguments.requiredPath("corpus-dir")
    val cache         = arguments.requiredPath("agreement-cache")
    val ThrowawayRun(configuration, harness, root, target) = ThrowawayRun.resolve(arguments, "seed the corpus into")
    val storages      = new tools.Collected[ConvergenceStorage]
    val done = try IdentityShadow.full(Set(country), corpusDir, root, harness.identityLiveGaps).headOption match {
      case None    => System.err.println(s"[UnmatchedClustersCapture] no cinema-scrapes-${country.code}.json.gz in $corpusDir"); false
      case Some(c) => Try(capture(configuration, target, root, c, out, cache, arguments.path("family-seed"), arguments.path("poster-cache"), storages))
        .fold({ e => System.err.println(s"[${c.label}] FAILED: ${e.getMessage}"); if !e.isInstanceOf[Refused] then e.printStackTrace(); false }, _ => true)
    } finally storages.foreach(s => Try(s.close()))
    if !done then sys.exit(1)
  }

  private def capture(configuration: settings.ProcessConfiguration, target: IntegrationMongoTarget, root: settings.FixtureRoot, c: Corpus,
                      out: Path, agreementCache: Path, familySeed: Option[Path], posterCache: Option[Path],
                      storages: tools.Collected[ConvergenceStorage]): Unit = {
    val harness = new settings.HarnessConfiguration(configuration.env)
    val w        = wiring(target, c, storages, root, configuration.env)
    val listings = listingsOf(w, c.normalizer)
    val source   = lookupsOf(c, w, c.gaps)
    val lookups  = new Memo(source)
    val whole     = IdentityResolver.resolve(listings, lookups, c.normalizer, ResolveInputs.Unpinned)
    val decisions = whole.decisions.filter(d => d.film.isEmpty && d.fallback.isEmpty && d.unanswered == 0)
    val unmatched = decisions.flatMap(_.members).toSet
    val subset    = listings.filter(l => unmatched(l.key))

    val recording = new UnmatchedClusters.Recording(lookups, described = Some(source))
    val cache     = new ExperimentCacheFetch(agreementCache)
    val docs      = new InMemoryTmdbDocuments
    // prod's own family answers first (`--family-seed`: `<db>.jsonl` exports of identity_family_answers), the rest filled
    familySeed.foreach(seed => FamilyAnswerFile.fileInto(docs, seed.resolve(FamilyAnswerFile.exportName(c.country.code))))
    val store     = new FamilyAnswerStore(docs, new MutableClock(java.time.Instant.parse("2026-10-04T00:00:00Z")), feed = new services.tmdb.FiledAnswerFeed)
    val families  = UnmatchedClusters.familiesOf(c.country)
    val sources   = LiveFamilySources.of(cache, c.country, families)
    val finds = new RecordedFinds(new clients.HttpTmdbClient(c.fetch, apiKey = Some(settings.TmdbApiKey(StubTmdbKey)), language = c.country.language, bodies = new _root_.tools.JsonBodies))
    val answers: Map[VoterFamily, FamilyAnswers] = families.map(f => f -> store.answers(f)).toMap
    val posterStore = new PosterAnswerStore(store, new MutableClock(java.time.Instant.parse("2026-10-04T00:00:00Z")))
    val posters     = CachedPosters.of(harness, c.country, posterCache)
    val catalogue   = new CatalogueFill(store, new MutableClock(java.time.Instant.parse("2026-10-04T00:00:00Z")), cache)

    // the records of the films the model leaned to and weighed best: what a take names, and what pooled facts read
    (decisions.flatMap(_.leaning.map(_.film)) ++ decisions.flatMap(_.trace.nodes.values.flatMap(_.candidate))).distinct.foreach(recording.film)
    def agree() = UnmatchedClusters.agree(decisions, subset, recording, answers, store.version, finds.answer, c.normalizer, posterStore,
      modules.wiring.AgreementWiring.identities(c.country.code), catalogue.answers,
        modules.wiring.AgreementWiring.listedOn(c.country.code))
    // a question its host never answers is given up on, kept in the fixture as unreachable, and asked again next capture
    val asked = new AgreementQuestionRounds(store, sources, c.label).run(() => agree())(o => Question.families(o.stage.wanted),
      pending = o => PicturesAndPages.wanted(o.stage.wanted, catalogue), beside = o => PicturesAndPages.file(o.stage.wanted, posters, posterStore, catalogue))
    val (outcome, rounds) = (asked.outcome, asked.rounds)
    val filed = docs.get(TmdbKind.Family, docs.fetchedBefore(TmdbKind.Family, Long.MaxValue).map(_._1))
    val capture = UnmatchedClusters.Capture(c.country, subset, decisions, recording.queries.asScala.toMap, recording.films.asScala.toMap,
      recording.details.asScala.toMap, recording.withDetail.asScala.toSet, filed, finds.found.asScala.toMap, recording.casts.asScala.toMap, asked.unreachable,
      // what the whole resolve read LIVE (an IMDb suggestion its recording lacked): the captured model decisions stand on
      // it, and a slice re-deciding them without it decides otherwise (identity-slice --faithfulness capture)
      c.liveAnswers(), recording.overviews.asScala.toMap, catalogue.unreachable)
    val written = writeCapture(out, c, capture)

    checkReplays(capture, written, outcome)
    println(s"[${c.label}] captured ${subset.size} listings in ${decisions.size} clusters; ${capture.queries.size} queries, ${capture.films.size} films, " +
      s"${filed.size} family answers after $rounds round(s), ${asked.unreachable.size} unreachable; takes ${UnmatchedClusters.takes(capture, outcome).size}")
    readVenuePagesAhead(c, harness, lookups, whole, unmatched, listings)
  }

  /** Writes `capture` as the country's fixture, unless its recording's detail reads were refused: never such a capture, so the
   *  run's PR keeps the checked-in one. The path written. */
  private def writeCapture(out: Path, c: Corpus, capture: UnmatchedClusters.Capture): Path = {
    val written = out.resolve(s"${c.country.code}.json.gz")
    val refused = UnmatchedClusters.hostsMissingDetail(capture)
    check(refused.isEmpty, s"listings marked as having venue detail, none of their host's stored — the recording's detail reads " +
      s"were refused; re-record the corpus once the host answers (host -> listings): $refused")
    UnmatchedClusters.write(written, capture)
    written
  }

  /** The TMDB finds of IMDb ids a capture asked: a find answered once is that answer in every later round, as the file holds it —
   *  never asked anew and then failed. */
  private final class RecordedFinds(tmdb: clients.TmdbClient) {
    val found = new java.util.concurrent.ConcurrentHashMap[ImdbId, Option[TmdbId]]()
    def answer(imdb: ImdbId): Answer[Option[TmdbId]] = Option(found.get(imdb)).fold(Try(tmdb.findByImdbId(imdb).map(_.id)).toOption
      .fold[Answer[Option[TmdbId]]](Answer.Unknown) { result => found.put(imdb, result); Answer.Known(result) })(Answer.Known(_))
  }

  /** The capture must replay to exactly what was captured: no question asked it never answered, none still wanted, the same takes. */
  private def checkReplays(capture: UnmatchedClusters.Capture, written: Path, outcome: UnmatchedClusters.Outcome): Unit = {
    val reread   = UnmatchedClusters.read(written)
    val replayed = UnmatchedClusters.replay(reread)
    val unasked  = UnmatchedClusters.unasked(reread, Question.families(replayed.stage.wanted))
    check(unasked.isEmpty, s"the capture replays asking what it never answered: ${unasked.take(5).mkString("; ")}")
    val wantedPosters   = replayed.stage.wanted.collect { case Question.Poster(q) => q }
    val wantedCatalogue = UnmatchedClusters.catalogueUnasked(reread, replayed.stage.wanted)
    check(wantedPosters.isEmpty, s"the capture replays wanting posters: ${wantedPosters.take(5).mkString("; ")}")
    check(wantedCatalogue.isEmpty, s"the capture replays wanting catalogue answers: ${wantedCatalogue.take(5).mkString("; ")}")
    val (live, again) = (UnmatchedClusters.takes(capture, outcome), UnmatchedClusters.takes(capture, replayed))
    // each listing whose take differs, both sides whole: the film, its basis and the explanation that made it
    check(again == live, {
      def side(ts: Seq[UnmatchedClusters.Take]) = ts.map(t => (t.venue, t.rawTitle) -> t).toMap
      val (was, now) = (side(live), side(again))
      val moved      = (was.keySet ++ now.keySet).toSeq.sorted.filter(k => was.get(k) != now.get(k))
      // a listing no film was taken for has no take: its decision says what it waits on, or why it was refused
      val keyOf      = capture.listings.map(l => (l.venue, l.rawTitle) -> l.key).toMap
      def decided(o: UnmatchedClusters.Outcome, k: (String, String)) = keyOf.get(k).flatMap(o.agreed.decisionOf.get)
        .fold("no decision")(d => s"${d.basis} unanswered ${d.unanswered}: ${d.explanation.mkString(" | ")}")
      s"the capture replays to other takes than it captured: ${moved.size} listing(s), ${replayed.unanswered.size} TMDB lookup(s) " +
        s"unanswered on replay${moved.take(20).map(k => s"\n  captured ${was.get(k)}\n    decided ${decided(outcome, k)}" +
          s"\n  replayed ${now.get(k)}\n    decided ${decided(replayed, k)}").mkString}"
    })
  }

  /** The venue pages the recorded tree lacks of the captured listings and the model's pooled takes (`LiveGapLeaf.readAhead`)
   *  — the page, and every gap met that holds its detail beside it (`LiveGapLeaf.gapsOf`: by its page's slug or its
   *  catalogue id) — read live and kept, for the next run to answer; what reading every unread page would cost beside it. */
  private def readVenuePagesAhead(c: Corpus, harness: settings.HarnessConfiguration, lookups: Memo, whole: services.identity.measures.Resolution,
                                  unmatched: Set[models.ListingKey], listings: Seq[Listing]): Unit = {
    val missed = c.missedKeys().collect { case key if key.startsWith("GET ") => key.drop(4) }
    def reads(ls: Seq[Listing]) = (ls.flatMap(_.page) ++ LiveGapLeaf.gapsOf(ls, missed)).distinct
    val unreadDetail = (l: Listing) => lookups.hasDetail(l) && lookups.unreadDetail(l)
    val ahead = reads(LiveGapLeaf.readAhead(whole.decisions, unmatched, listings, unreadDetail))
    println(s"[${c.label}] unread venue pages: ${ahead.size} read(s) ahead; every unread page of the corpus ${reads(listings.filter(unreadDetail)).size}")
    if ahead.nonEmpty && harness.identityLiveGaps.isDefined then {
      val read = LiveGapLeaf.readPages(ahead)
      println(s"[${c.label}] read $read of ${ahead.size} venue page(s) the tree lacks live" + (if read > 0 then " — capture again to read them" else ""))
    }
  }
}
