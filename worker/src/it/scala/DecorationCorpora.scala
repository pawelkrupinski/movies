package integration

import scripts.IdentityCalibrationData.{TmdbAnswers, languageOf}
import services.identity.*
import services.identity.measures.{Listing, Resolution, ResolverDecision}
import models.ListingKey
import tools.{ConvergenceStorage, IntegrationMongoTarget}

import java.nio.file.{Files, Paths}
import services.identity.vocabulary.TitleDecorations

/** The recorded full corpora the decoration experiments resolve (`IdentityDecorationCandidates`,
 *  `IdentityDecorationTokens`): every country's listings with memoised lookups (the recording, its gaps asked live with
 *  the live-gaps key), the recorded film records' titles, and a resolve of them all under a decoration set. */
final class DecorationCorpora(configuration: settings.ProcessConfiguration, storages: tools.Collected[ConvergenceStorage]) {
  import DecorationCorpora.*

  private val harness = new settings.HarnessConfiguration(configuration.env)

  private val target = IntegrationMongoTarget.from(configuration).getOrElse(sys.error("MONGODB_URI names no throwaway Mongo"))
  target.requireThrowaway()
  private val corpusDir = harness.identityCorpusDirectory.getOrElse(sys.error("KINOWO_IDENTITY_CORPUS_DIR")).value

  val loaded: Seq[Loaded] = IdentityShadow.full(harness.identityFullCorpora.value, corpusDir, harness.fixtureRoot, harness.identityLiveGaps)
    .map { c =>
      val w = IdentityShadow.wiring(target, c, storages, harness.fixtureRoot, configuration.env)
      Loaded(c, IdentityShadow.listingsOf(w, c.normalizer), IdentityShadow.memoLookupsOf(c, w))
    }

  /** Each country's recorded TMDB answers (the recording alone: nothing is asked live). */
  lazy val answers: Map[String, TmdbAnswers] = loaded.map { l =>
    l.c.country.code -> new TmdbAnswers(Seq(Paths.get(harness.fixtureRoot.of(s"enrichment-${l.c.country.code}"))).filter(Files.isDirectory(_)),
      Map.empty, languageOf(l.c.country))
  }.toMap

  /** Every recorded film record's titles: title, original title, alternative titles. */
  lazy val records: Seq[String] = answers.values.toSeq.flatMap(_.films.flatMap(f => Seq(f.title) ++ f.originalTitle ++ f.alternativeTitles))

  val byKey: Map[(String, ListingKey), Listing] = loaded.flatMap(l => l.listings.map(x => (l.c.country.code, x.key) -> x)).toMap

  /** Every listing's film under `decorations`, by country and key. */
  def resolveAll(decorations: TitleDecorations): Map[(String, ListingKey), Taken] = loaded.flatMap { l =>
    val started = System.nanoTime()
    val r = IdentityResolver.resolve(l.listings, l.lookups, l.c.normalizer, ResolveInputs.Unpinned.copy(decorations = decorations))
    println(f"[${l.c.label}] resolved ${l.listings.size} listings in ${(System.nanoTime() - started) / 1e9}%.1fs; unanswered ${r.unknownQueries}")
    val clusterOf = r.decisions.zipWithIndex.flatMap { case (d, i) => d.members.map(_ -> i) }.toMap
    l.listings.map { x =>
      val d = r.decisionOf(x.key)
      val film = d.film.map(id => s"tmdb:$id").orElse(d.fallback.filter(_.source == "imdb").map(f => s"imdb:${f.id}")).getOrElse("")
      val record = d.film.flatMap(r.films.get)
      (l.c.country.code, x.key) -> Taken(film, clusterOf.getOrElse(x.key, -1), record.fold("")(f => s"${f.title} (${f.year.fold("?")(_.toString)})"),
        record.toSeq.flatMap(f => Seq(f.title) ++ f.originalTitle ++ f.alternativeTitles))
    }
  }.toMap
}

object DecorationCorpora {
  final case class Loaded(c: IdentityShadow.Corpus, listings: Seq[Listing], lookups: IdentityShadow.Memo) {
    /** The listings resolved whole with no pin. */
    lazy val unpinned: Resolution = IdentityResolver.resolve(listings, lookups, c.normalizer, ResolveInputs.Unpinned)
    lazy val byKey: Map[ListingKey, Listing] = listings.map(x => x.key -> x).toMap
    /** Each listing's node, every candidate scored as a resolve scores it. */
    lazy val nodeOf: Map[ListingKey, IdentityResolver.NodeEvidence] =
      IdentityResolver.evidenceOf(listings, lookups, c.normalizer)(_ => true).flatMap(n => n.keys.map(_ -> n)).toMap
  }
  /** `decisions` of the listings no decision of `covered` takes: what the model decided beyond the unmatched fixture's clusters,
   *  a pinned decision left out. */
  def beyond(covered: Set[ListingKey], decisions: Seq[ResolverDecision]): Seq[ResolverDecision] =
    decisions.filter(_.basis != ResolverDecision.Basis.Pinned).flatMap { d =>
      val kept = d.members.filterNot(covered)
      Option.when(kept.nonEmpty)(d.copy(members = kept)(d.trace))
    }
  /** One listing's film under a decoration set: `tmdb:<id>`, `imdb:<tt>` for a fallback, `""` for none; its cluster, and
   *  the TMDB record's display line and titles. */
  final case class Taken(film: String, cluster: Int, title: String, titles: Seq[String] = Nil)
}
