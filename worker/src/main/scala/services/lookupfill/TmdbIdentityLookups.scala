package services.lookupfill

import models.{ImdbId, TmdbId}
import scala.util.Try

import clients.TmdbClient
import services.cinemas.common.PageReader
import services.enrichment.ImdbClient
import services.identity.*
import services.identity.measures.Film
import services.identity.measures.{FallbackIds, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ImdbSuggestion, ProseWords}
import services.lookupfill.TmdbIdentityReads.*
import tools.concurrent.KeyedFlight

/**
 * [[IdentityLookups]] answered by TMDB, IMDb's title suggestions and the venues' own detail pages
 * — the raw primitives only: one yearless title search's results, a person's filmography, the
 * films IMDb suggests for a title, the titles it lists one under, the TMDB film an IMDb id finds, a film's record
 * (`TmdbClient.identityRecord`, parsed by the calibration's own `TmdbFilmRecord`) -- each search built of them as the
 * store's is ([[ComposedSearches]]). `tmdb` and `imdb`
 * draw from one fetch, so the store observes, and a replay answers, both alike. No choice between
 * candidates is made here (that is the resolver's score), and nothing is memoised across calls,
 * so an answer is a function of its argument and of what the source holds.
 *
 * A lookup that throws, or that met a request its source could not answer (`gaps`: a hermetic
 * replay's), is [[Answer.Unknown]], never an empty answer — `TmdbClient` turns a failed read into
 * an empty one, which would read as "no such film". Production builds a cut-over model's
 * live fallback over it (`StoredFirstLookups`), where lookups run side by side on the prefetch's
 * threads; the offline harness over a recorded replay (`IdentityLookupSweep`), one
 * lookup at a time or, in a convergence leg, on its pool of prefetch threads.
 */
final class TmdbIdentityLookups(tmdb: TmdbClient, imdb: ImdbClient, pageReaders: Seq[PageReader],
                                gaps: TmdbIdentityLookups.Gaps = TmdbIdentityLookups.NoGaps,
                                suggestions: TmdbIdentityLookups.SuggestionReads = TmdbIdentityLookups.suggestionReads(KeyedFlight.Answers.Freed))
    extends IdentityLookups {

  private val venueDetails = new VenueDetails(pageReaders, gaps)

  private def answered[A](read: => A): Answer[A] = gaps.answered(read)

  override def hasDetail(listing: Listing): Boolean = venueDetails.hasDetail(listing)

  override def detail(listing: Listing): Answer[Option[DetailFacts]] = venueDetails.detail(listing)

  override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = ComposedSearches.candidates(database, query)

  /** TMDB's and IMDb's answers to each step of a search, each step read on its own ([[answered]]). */
  private object database extends FilmDatabase {
    def titled(text: String): Answer[Seq[Hit]] =
      answered(tmdb.searchAsRanked(text).getOrElse(throw new IllegalStateException("no TMDB key")).map(TmdbIdentityLookups.hitOf))
    def directed(name: String): Answer[Seq[Hit]] =
      answered(tmdb.findPersonCandidates(CandidateQuery.personName(name))
        .flatMap(tmdb.personFilmography).map(TmdbIdentityLookups.hitOf).distinctBy(_.tmdbId))
    def suggestedMovies(title: String): Answer[Seq[ImdbSuggestion]] = suggested(title).map(_.movies)
    def suggestedDirectors(title: String): Answer[Seq[String]]      = suggested(title).map(_.directors)
    def titlesOf(film: ImdbId): Answer[Seq[String]]                  = answered(imdb.titlesOf(film))
    def found(film: ImdbId): Answer[Option[Hit]]                     = answered(tmdb.findByImdbId(film).map(TmdbIdentityLookups.hitOf))
  }

  // A title's IMDb suggestions answer three questions — the films IMDb suggests (`Imdb`), those it lists under the title
  // (`ImdbTitled`) and the director its closing bracket credits (`TitleCredit`) — which a prefetch asks side by side:
  // one read serves every question asking while it runs, AS ANSWERED (a read that met a gap or threw is Unknown to all
  // of them, never an empty list). Nothing is kept once it returns: what was answered is filed in the TMDB store, and
  // what was not is remembered per question, by `QuestionMemory`. Unless the reads keep their answers ([[live]]): a
  // lookup fill's round, made for the round alone, asks a title's questions one after another and owes one ask per
  // question — its reads serve every question of the round. The model's live asks share one flight across the lookups
  // built for each ask (`LiveAsks.perAsk`).
  private def suggested(title: String): Answer[ImdbClient.Suggested] = suggestions.once(title)(answered(imdb.suggestionsFor(title)))

  override def film(tmdbId: TmdbId): Answer[Option[Film]] =
    if (FallbackIds.isFallback(tmdbId)) FallbackIds.imdbId(tmdbId).fold[Answer[Option[Film]]](Answer.Known(None))(tt => answered(imdb.identityRecord(tt)))
    else answered(tmdb.identityRecord(tmdbId))

  override def cast(tmdbId: TmdbId): Answer[Option[Seq[String]]] = FallbackIds.tmdbOnly(tmdbId)(answered(tmdb.identityCast(tmdbId)))

  override def overview(tmdbId: TmdbId): Answer[Option[ProseWords]] = FallbackIds.tmdbOnly(tmdbId)(answered(tmdb.identityOverview(tmdbId)))
}

object TmdbIdentityLookups {
  /** TMDB's (`tmdb`, reading through `fetch`) and IMDb's live lookups over one `fetch`, no venue pages, each title's
   *  IMDb suggestions read once for all the lookups ask: a fill round's and a refresh's. */
  def live(tmdb: TmdbClient, fetch: tools.HttpFetch, gaps: Gaps = NoGaps): TmdbIdentityLookups =
    new TmdbIdentityLookups(tmdb, new ImdbClient(fetch), Nil, gaps, suggestionReads(KeyedFlight.Answers.Kept))

  /** A title's IMDb suggestions, read once per title while a read runs -- and with `keepAnswers`, once for good. */
  type SuggestionReads = KeyedFlight[String, Answer[ImdbClient.Suggested]]
  def suggestionReads(answers: KeyedFlight.Answers): SuggestionReads = new KeyedFlight(Answer.Unknown, answers)

  /** A TMDB film row as the model's candidate — from a live answer here, or a normalized one. */
  def hitOf(r: TmdbClient.SearchResult): Hit = Hit(r.id, r.title, r.originalTitle, r.releaseYear, r.popularity)

  /** `read` as an [[Answer]]: `Unknown` when it threw or met a gap in its source. */
  trait Gaps {
    def answered[A](read: => A): Answer[A]
  }

  /** A source that answers every request it is asked (a live one, or the TMDB store with
   *  live fallbacks): only a throw is `Unknown`, and lookups read side by side. */
  object NoGaps extends Gaps {
    def answered[A](read: => A): Answer[A] = Try(read).fold(_ => Answer.Unknown, Answer.Known(_))
  }
}
