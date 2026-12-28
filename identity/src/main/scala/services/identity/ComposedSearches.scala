package services.identity

import models.ImdbId
import services.identity.measures.{FallbackIds, IdentityMeasures}
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, ImdbSuggestion, toAnswer}

/**
 * A film database's answers to the single steps a search is built of: TMDB's title search and director walk, IMDb's
 * suggestions for a title (its movies and its directors) and the titles IMDb lists a film under, and the TMDB film an
 * IMDb id finds. Answered as TMDB and IMDb answer (`TmdbIdentityLookups`), or as the TMDB store filed those answers
 * (`StoredTmdbLookups`); [[ComposedSearches]] builds every [[CandidateQuery]] of them, one way for both. A step its
 * source cannot answer yet is `Unknown`, never an empty answer.
 */
trait FilmDatabase {
  /** TMDB's title search, in TMDB's OWN order: a film's rank in it is the `search.rank` measure, fitted on that order. */
  def titled(text: String): Answer[Seq[Hit]]
  /** Every person the name could mean, each with what they directed — or, with no directing credit, wrote (a venue may
   *  print the writer). */
  def directed(name: String): Answer[Seq[Hit]]
  /** The movies IMDb suggests for the title, in its order. */
  def suggestedMovies(title: String): Answer[Seq[ImdbSuggestion]]
  /** The people IMDb suggests for the title known for directing, in its order. */
  def suggestedDirectors(title: String): Answer[Seq[String]]
  /** Every title IMDb lists the film under: its title, its original and its AKAs. */
  def titlesOf(film: ImdbId): Answer[Seq[String]]
  /** The TMDB film IMDb's id finds — its first — or `None` where TMDB holds none. */
  def found(film: ImdbId): Answer[Option[Hit]]

  /** Every film `query` names, built of these steps ([[ComposedSearches]]). */
  final def search(query: CandidateQuery): Answer[Seq[Hit]] = ComposedSearches.candidates(this, query)
}

/** Every [[CandidateQuery]] as the steps of a [[FilmDatabase]]: ONE reading for the live lookups and the store's. Each
 *  step is asked, in order, before the answers are combined: a search waits (`Unknown`) on any step it reads. */
object ComposedSearches {
  def candidates(database: FilmDatabase, query: CandidateQuery): Answer[Seq[Hit]] = query match {
    case CandidateQuery.Title(text)        => database.titled(text)
    case CandidateQuery.Director(name)     => database.directed(name)
    case CandidateQuery.TitleCredit(title) => creditedDirector(database, title)
    case CandidateQuery.Imdb(title)        => imdbSuggested(database, title)
    case CandidateQuery.ImdbTitled(title)  => imdbListed(database, title)
  }

  /** The director IMDb suggests for the very title, named whole by its closing bracket ([[TitleCredit.named]]) -- his
   *  films, as a director's walk. */
  private def creditedDirector(database: FilmDatabase, title: String): Answer[Seq[Hit]] =
    database.suggestedDirectors(title).flatMap(directors =>
      TitleCredit.named(title, directors).fold[Answer[Seq[Hit]]](Answer.Known(Nil))(database.directed))

  /** The films IMDb suggests for the title (its first [[ImdbSuggestion.Followed]]), each found in TMDB by its IMDb id. */
  private def imdbSuggested(database: FilmDatabase, title: String): Answer[Seq[Hit]] =
    database.suggestedMovies(title).flatMap { movies =>
      val ids = if title.trim.isEmpty then Nil else ImdbSuggestion.followed(movies)
      Answer.sequence(ids.map(database.found)).map(_.flatten.distinctBy(_.tmdbId))
    }

  /** The films IMDb lists under the title ([[listedUnder]]), each found in TMDB by its IMDb id, the ones TMDB lacks as
   *  fallbacks ([[titledHits]]). */
  private def imdbListed(database: FilmDatabase, title: String): Answer[Seq[Hit]] =
    database.suggestedMovies(title).flatMap(movies =>
      listedUnder(title, movies, database.titlesOf(_).answered).toAnswer.flatMap(ids =>
        Answer.sequence(ids.map(id => database.found(id).map(id -> _))).map(found =>
          titledHits(found.map(_._2.toSeq), fallbackHits(found.collect { case (id, None) => id }, movies)))))

  /** Which of IMDb's first [[ImdbSuggestion.Followed]] movie suggestions for `title` IMDb lists under `title` itself, in
   *  any language: the one it displays (`l`), or else one of the titles `titlesOf` reads for it — compared as the
   *  resolver keys titles (`IdentityMeasures.key`: case, accents and punctuation aside, so "Kuźma" is "Kuzma").
   *  `None` while a suggestion's titles are unknown. */
  def listedUnder(title: String, movies: Seq[ImdbSuggestion], titlesOf: ImdbId => Option[Seq[String]]): Option[Seq[ImdbId]] = {
    val wanted = IdentityMeasures.key(title)
    val first  = movies.distinctBy(_.id).take(ImdbSuggestion.Followed)
    val named  = first.map { s =>
      if wanted.isEmpty then Some(false)
      else if s.title.exists(IdentityMeasures.key(_) == wanted) then Some(true)
      else titlesOf(s.id).map(_.exists(IdentityMeasures.key(_) == wanted))
    }
    Option.when(named.forall(_.isDefined))(first.zip(named.flatten).collect { case (s, true) => s.id })
  }

  /** The films IMDb lists under a title, each found in TMDB by its IMDb id — none at all when one of them is not:
   *  the title then names a film TMDB has no record of beside the one it has (Hayakawa's 2025 "Renoir" beside
   *  Bourdos's 2012 one), and the one found is not the ONE film IMDb lists under it. */
  private def everyTitled(found: Seq[Seq[Hit]]): Seq[Hit] = if found.exists(_.isEmpty) then Nil else found.flatten.distinctBy(_.tmdbId)

  /** An IMDb-titled answer: the TMDB films found ([[everyTitled]]), and the ones TMDB holds no record of as fallback
   *  candidates ([[fallbackHits]]) — which no TMDB rule weighs. */
  def titledHits(found: Seq[Seq[Hit]], fallbacks: Seq[Hit]): Seq[Hit] = everyTitled(found) ++ fallbacks

  /** The IMDb titles `ids` (those TMDB holds no record of) as fallback candidates, each as IMDb's suggestion names it —
   *  no popularity, since IMDb's suggestion order is no TMDB popularity. */
  private def fallbackHits(ids: Seq[ImdbId], movies: Seq[ImdbSuggestion]): Seq[Hit] =
    ids.distinct.flatMap(tt => FallbackIds.ofImdbId(tt).map { id =>
      val named = movies.find(_.id == tt)
      Hit(id, named.flatMap(_.title).getOrElse(tt.value), None, named.flatMap(_.year), 0.0)
    })
}
