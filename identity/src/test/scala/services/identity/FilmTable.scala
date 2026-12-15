package services.identity

import services.identity.measures.{FallbackIds, Film, IdentityMeasures, Listing}
import models.{Cinema, ImdbId, TmdbId}
import models.ListingKey
import services.titles.TitleNormalizer
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ImdbSuggestion}

/** A film database of `films`: search by all-words containment of a title or an alternative title,
 *  the directors' filmographies, IMDb's suggestions of a title (the films it lists under it), and each
 *  film's record -- every query built of those steps as production's are ([[ComposedSearches]]). */
final class FilmTable(films: Seq[FilmTable.F], normalizer: TitleNormalizer, tmdbNumbered: Boolean = true) extends IdentityLookups {
  import FilmTable.F
  private def words(s: String) = services.titles.TitleContainment.tokens(normalizer.searchQuery(s)).toSet
  private def hit(f: F) = Hit(TmdbId(f.id), f.title, None, Some(f.year), f.popularity)
  override def hasDetail(l: Listing): Boolean = false
  /** `tmdbNumbered` false: the table's ids are a family's own numbers, as `agreement.FamilyLookups`' are. */
  override def numbersFilmsByTmdbId: Boolean = tmdbNumbered
  override def detail(l: Listing): Answer[Option[DetailFacts]] = Answer.Known(None)
  private val inTmdb = films.filterNot(_.imdbOnly)
  override def candidates(q: CandidateQuery): Answer[Seq[Hit]] = ComposedSearches.candidates(database, q)
  private def imdbIdOf(f: F) = ImdbId(f"tt${f.id}%07d")
  private def byImdbId(id: ImdbId) = films.find(imdbIdOf(_) == id)
  /** The table's films as each step of a search reads them: TMDB's search by all-words containment, a director's films
   *  by his name or an alias, IMDb's suggestions of a title it lists them under ([[F.suggested]]), and every director
   *  the table holds suggested by name. */
  private object database extends FilmDatabase {
    def titled(text: String): Answer[Seq[Hit]] = {
      val want = words(text)
      Answer.Known(inTmdb.filter(f => f.searched && want.nonEmpty && (f.title +: (f.original.toSeq ++ f.alternatives.diff(f.unindexed))).exists(t => want.subsetOf(words(t))))
        .sortBy(-_.popularity).map(hit))
    }
    def directed(name: String): Answer[Seq[Hit]] = Answer.Known(inTmdb.filter(f => f.director == name || f.directorAliases.contains(name)).map(hit))
    def suggestedMovies(title: String): Answer[Seq[ImdbSuggestion]] =
      Answer.Known(films.filter(f => f.suggested && (f.title +: f.imdbTitles).exists(t => words(t) == words(title) || IdentityMeasures.key(t) == IdentityMeasures.key(title)))
        .map(f => ImdbSuggestion(imdbIdOf(f), Some(f.title), Some(f.year), f.id)))
    def suggestedDirectors(title: String): Answer[Seq[String]] = Answer.Known(inTmdb.map(_.director).filter(_.nonEmpty))
    def titlesOf(film: ImdbId): Answer[Seq[String]] = Answer.Known(byImdbId(film).toSeq.flatMap(f => f.title +: f.imdbTitles))
    def found(film: ImdbId): Answer[Option[Hit]] = Answer.Known(byImdbId(film).filterNot(_.imdbOnly).map(hit))
  }
  // A record crediting nobody (an empty director) and with no runtime (0), as a broadcast's is.
  override def film(id: TmdbId): Answer[Option[Film]] = {
    val found = FallbackIds.unapply(id).fold(inTmdb.find(f => TmdbId(f.id) == id)) { case (_, number) => films.find(f => f.imdbOnly && f.id == number) }
    Answer.Known(found.map(f =>
      Film(f.title, f.original, f.alternatives ++ (if (f.imdbOnly) f.imdbTitles else Nil), Some(f.year), Some(f.runtime).filter(_ > 0),
        Some(Seq(f.director).filter(_.nonEmpty)), Some(f.countries).filter(_.nonEmpty), if (f.imdbOnly) None else Some(f.popularity),
        imdbNumber = f.id, released = f.released, releaseCountries = f.releaseCountries, releases = f.releases)))
  }
}

object FilmTable {

  /** `table`, but every search answered by `search` (handed the query). */
  def searching(table: FilmTable)(search: CandidateQuery => Answer[Seq[Hit]]): IdentityLookups =
    new ForwardingIdentityLookups(table) {
      override def candidates(q: CandidateQuery): Answer[Seq[Hit]] = search(q)
    }

  /** `table`, but every listing has a detail page crediting what `credits` holds for it, read afresh at each ask. */
  def withCredits(table: FilmTable, credits: => Map[ListingKey, Seq[String]]): IdentityLookups =
    PagedLookups.everywhere(table)(l => credits.get(l.key).map(ds => DetailFacts(None, ds, None, None)))

  /** `searched`: TMDB's search returns the film (a record its index misses is reached only by the
   *  IMDb id IMDb lists under its title). `directorAliases`: the other names TMDB's person search finds its
   *  director by — a Latin spelling of one its credits write in another script. `imdbTitles`: the titles IMDb lists it
 *  under besides its own (its AKAs), which IMDb's suggestions match a query against. `imdbOnly`: a film TMDB holds no
 *  record of — only the IMDb-titled question answers it, under its fallback id ([[FallbackIds]]). `released`: the day TMDB
 *  dates its release, a broadcast's air date. `releaseCountries`: the countries TMDB dates a release in, codes run
 *  together ([[Film.releaseCountries]]). `original`: its original title, when TMDB's localised one is
 *  another ("RBO 2026/27: Schwanensee (The Royal Ballet)" of "Royal Ballet & Opera 2026/27: Swan Lake"). `unindexed`: the
 *  alternatives among its titles TMDB's search does not match a query against (Kiselyov's "Mira", 864101, which a search
 *  for "Mira" does not return, only one for "Last Signal"). `suggested`: IMDb's suggestions for a title it carries list it —
 *  they list a title's best-known films only (Kiselyov's "Mira" alone, of the eight). */
  final case class F(id: Int, title: String, year: Int, director: String, runtime: Int, popularity: Double = 10.0,
                     alternatives: Seq[String] = Nil, searched: Boolean = true, countries: Seq[String] = Nil,
                     directorAliases: Seq[String] = Nil, imdbTitles: Seq[String] = Nil, imdbOnly: Boolean = false,
                     released: Option[java.time.LocalDate] = None, releaseCountries: Option[String] = None,
                     releases: Option[String] = None, original: Option[String] = None, unindexed: Seq[String] = Nil,
                     suggested: Boolean = true)

  /** A listing publishing only its title and what it is given, keyed as a page-less venue keys it. */
  def listing(venue: Cinema, title: String, year: Option[Int] = None, director: Option[String] = None,
              runtime: Option[Int] = None): Listing =
    Listing(venue, ListingKey.Published(venue.displayName, title, year, director.toSeq), title, title, title, year,
      director.toSeq, runtime, None, None)
}
