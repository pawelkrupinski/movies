package services.identity

import services.identity.measures.{IdentityMeasures, Listing}
import models._
import models.ListingKey
import services.titles.TitleNormalizer

import scala.util.Random
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ImdbSuggestion}

/**
 * Random corpora shaped like the ones that broke, with a synthetic film database honest to the
 * lookup contract (every answer a function of its argument alone):
 *
 *  - several films under one title (Belle 2013/2021, the "A Star Is Born"s), a numbered sequel
 *    beside its original, a title contained in another ("Faust" / "Zärtlich kreist die Faust");
 *  - programme banners and decorations ("Filmowy Klub Seniora - X", "Oficjalna premiera: X"),
 *    bracketed re-release years ("X (2026)"), shouted titles;
 *  - films the database has no entry for (a broadcast; `tmdbShare` the share it holds), venues publishing a random subset of
 *    year, director and runtime — some only on a detail page;
 *  - GAPS: a deterministic share of queries and film records the source cannot answer, as the
 *    recorded trees cannot.
 *
 * `truth` maps each listing key to the film it really is — a test label, never an input; `films` the films drawn, which
 * another source's answers may be made of.
 */
final case class GeneratedIdentityCorpus(listings: Seq[Listing], lookups: IdentityLookups, truth: Map[ListingKey, Int],
                                         films: Seq[GeneratedIdentityCorpus.Film] = Nil)

object GeneratedIdentityCorpus {

  final case class Film(id: Int, title: String, year: Int, director: String, runtime: Int, tmdbId: Option[Int], popularity: Double)

  val Venues: Seq[Cinema] = Seq(Multikino, Helios, KinoApollo, KinoMuza, Rialto, CinemaCityKinepolis, CinemaCityPoznanPlaza)

  private val Bases = Seq("Lalka", "Belle", "Samson i Dalila", "Opętanie", "Faust", "Zärtlich kreist die Faust", "Matilda",
    "Pressure", "Toy Story", "It Ends", "It Ends with Us", "A Star Is Born", "Happy Together", "Digger")
  private val Directors = Seq("Wojciech Has", "Amma Asante", "Mamoru Hosoda", "Cecil B. DeMille", "Darko Tresnjak",
    "Andrzej Żuławski", "F.W. Murnau", "Danny DeVito", "Wong Kar Wai", "Justin Baldoni", "Alexander Ullom", "George Cukor")
  private val Years = Seq(1926, 1954, 1976, 1990, 2013, 2018, 2021, 2025, 2026)

  /** The model specs' usual corpus: 12 films, 48 listings of `seed`. */
  def standard(seed: Long, normalizer: TitleNormalizer): GeneratedIdentityCorpus = generate(seed, normalizer, films = 12, listings = 48)

  /** [[standard]] and its lookups, the fill answering from the same seed. */
  def filled(seed: Long, normalizer: TitleNormalizer): (GeneratedIdentityCorpus, FillingLookups) = {
    val corpus = standard(seed, normalizer)
    (corpus, FillingLookups.seeded(corpus.lookups, seed))
  }

  /** `tmdbIdOf`: the TMDB id the `i`th film is filed under -- another bijection relabels the corpus, nothing else moving
   *  (the relabelling property: no decision may turn on an id). */
  def generate(seed: Long, normalizer: TitleNormalizer, films: Int = 10, listings: Int = 40, tmdbShare: Double = 0.85,
               tmdbIdOf: Int => Int = 1000 + _): GeneratedIdentityCorpus = {
    val rnd = new Random(seed)
    val universe = (1 to films).map { i =>
      val base  = Bases(rnd.nextInt(Bases.size))
      val title = if (rnd.nextDouble() < 0.12) s"$base 2" else base
      Film(i, title, Years(rnd.nextInt(Years.size)), Directors(rnd.nextInt(Directors.size)), 80 + rnd.nextInt(100),
        Option.when(rnd.nextDouble() < tmdbShare)(tmdbIdOf(i)), math.round(rnd.nextDouble() * 1000) / 10.0)
    }.distinctBy(f => (f.title, f.year))
    val detailVenues = Venues.zipWithIndex.collect { case (v, i) if i % 3 == 0 => v.displayName }.toSet
    val made = (1 to listings).map { _ =>
      val film  = universe(rnd.nextInt(universe.size))
      val venue = Venues(rnd.nextInt(Venues.size))
      val spelling = rnd.nextInt(7) match {
        case 0 => s"Filmowy Klub Seniora - ${film.title}"
        case 1 => s"${film.title} (${film.year})"
        case 2 => film.title.toUpperCase(java.util.Locale.ROOT)
        case 3 => s"${film.title} (2026)"
        case 4 => s"Oficjalna premiera: ${film.title}"
        case _ => film.title
      }
      val page      = Some(s"${venue.displayName}/${film.id}/${spelling.hashCode}")
      val year      = Option.when(rnd.nextDouble() < 0.4)(film.year)
      val directors = if (rnd.nextDouble() < 0.4 && !detailVenues(venue.displayName)) Seq(film.director) else Nil
      val runtime   = Option.when(rnd.nextDouble() < 0.4)(film.runtime)
      val key       = ListingKey.Native(venue.displayName, page.get, spelling)
      Listing(venue, key, spelling, spelling, spelling, year, directors, runtime, page, None) -> film
    }.distinctBy(_._1.key)
    val truth  = made.map { case (l, f) => l.key -> f.id }.toMap
    val byKey  = made.map { case (l, f) => l.key -> f }.toMap
    val lookups = new SyntheticLookups(universe, normalizer) {
      override def hasDetail(l: Listing): Boolean = detailVenues(l.venue) && l.page.isDefined
      override def detail(l: Listing): Answer[Option[DetailFacts]] =
        Answer.Known(byKey.get(l.key).map(f => DetailFacts(None, Seq(f.director), None, None)))
    }
    GeneratedIdentityCorpus(made.map(_._1), lookups, truth, universe)
  }

  /** A film database over `universe`: TMDB's search (every film whose title holds all the query's
   *  words, most popular first), filmographies, IMDb's suggestions of a title (its own films) and
   *  records, every query built of those steps as production's are ([[ComposedSearches]]).
   *  One query in eleven and one record in seven are GAPS. */
  class SyntheticLookups(universe: Seq[Film], normalizer: TitleNormalizer) extends PagelessLookups {
    private val known = universe.filter(_.tmdbId.isDefined)
    private def words(s: String) = services.titles.TitleContainment.tokens(normalizer.searchQuery(s)).toSet
    private def hit(f: Film) = Hit(TmdbId(f.tmdbId.get), f.title, None, Some(f.year), f.popularity)
    override def candidates(q: CandidateQuery): Answer[Seq[Hit]] =
      if (math.abs(q.sortKey.hashCode) % 11 == 0) Answer.Unknown else ComposedSearches.candidates(database, q)
    private def imdbIdOf(f: Film) = ImdbId(f"tt${f.tmdbId.get}%07d")
    /** The universe as each step of a search reads it: TMDB's search, most popular first, a director's films, and IMDb
     *  suggesting a title's films (its own), each found in TMDB, and every director by name. */
    private object database extends FilmDatabase {
      def titled(text: String): Answer[Seq[Hit]] = {
        val want = words(text)
        Answer.Known(known.filter(f => want.nonEmpty && want.subsetOf(words(f.title))).sortBy(f => (-f.popularity, f.id)).map(hit))
      }
      def directed(name: String): Answer[Seq[Hit]] = Answer.Known(known.filter(_.director == name).sortBy(_.id).map(hit))
      def suggestedMovies(title: String): Answer[Seq[ImdbSuggestion]] =
        Answer.Known(known.filter(f => words(f.title) == words(title) || IdentityMeasures.key(f.title) == IdentityMeasures.key(title)).sortBy(_.id)
          .map(f => ImdbSuggestion(imdbIdOf(f), Some(f.title), Some(f.year), f.id)))
      def suggestedDirectors(title: String): Answer[Seq[String]] = Answer.Known(known.map(_.director))
      def titlesOf(film: ImdbId): Answer[Seq[String]] = Answer.Known(known.filter(imdbIdOf(_) == film).map(_.title))
      def found(film: ImdbId): Answer[Option[Hit]]     = Answer.Known(known.find(imdbIdOf(_) == film).map(hit))
    }
    // the films' order and which records never answer are the films' own -- by their index, never their TMDB id -- so a
    // corpus relabelled ([[generate]]'s `tmdbIdOf`) is the same data under other ids; filed under 1000 + index, as before
    override def film(tmdbId: TmdbId): Answer[Option[services.identity.measures.Film]] =
      if (known.find(_.tmdbId.contains(tmdbId)).fold(tmdbId.value)(f => 1000 + f.id) % 7 == 0) Answer.Unknown
      else Answer.Known(known.find(_.tmdbId.contains(tmdbId)).map(f =>
        services.identity.measures.Film(f.title, None, Nil, Some(f.year), Some(f.runtime), Some(Seq(f.director)), None, Some(f.popularity))))
  }
}
