package services.identity

import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*

import models.{ImdbId, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.FallbackIds
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, ImdbSuggestion}
import ratchets.testsupport.ThePoint.thePoint

/** Every query kind built of a film database's steps, ONE way for the live lookups and the store's. */
class ComposedSearchesSpec extends AnyFlatSpec with Matchers {

  private def hit(id: Int, title: String) = Hit(TmdbId(id), title, None, Some(2025), 1.0)
  private def tt(n: Int)                  = ImdbId(f"tt$n%07d")
  private def movie(n: Int, title: String) = ImdbSuggestion(tt(n), Some(title.toLowerCase(java.util.Locale.ROOT)), Some(2025), n)

  /** A database answering each step from its maps, a step it holds nothing for `Unknown`; every step asked is noted. */
  private final class Steps(searches: Map[String, Seq[Hit]] = Map.empty, walks: Map[String, Seq[Hit]] = Map.empty,
                            movies: Map[String, Seq[ImdbSuggestion]] = Map.empty, directors: Map[String, Seq[String]] = Map.empty,
                            titles: Map[ImdbId, Seq[String]] = Map.empty, finds: Map[ImdbId, Option[Hit]] = Map.empty) extends FilmDatabase {
    val asked = new ConcurrentLinkedQueue[String]()
    private def step[K, A](name: String, held: Map[K, A], key: K): Answer[A] = {
      asked.add(s"$name $key")
      held.get(key).fold[Answer[A]](Answer.Unknown)(Answer.Known(_))
    }
    def titled(text: String)              = step("titled", searches, text)
    def directed(name: String)            = step("directed", walks, name)
    def suggestedMovies(title: String)    = step("movies", movies, title)
    def suggestedDirectors(title: String) = step("directors", directors, title)
    def titlesOf(film: ImdbId)            = step("titles", titles, film)
    def found(film: ImdbId)               = step("found", finds, film)
  }

  "A title or a director" should "be the database's own search and walk" in {
    val steps = new Steps(searches = Map("Es" -> Seq(hit(1, "It"))), walks = Map("Ulrich Schamoni" -> Seq(hit(2, "Es"))))
    steps.search(CandidateQuery.Title("Es")) shouldBe Answer.Known(Seq(hit(1, "It")))
    steps.search(CandidateQuery.Director("Ulrich Schamoni")) shouldBe Answer.Known(Seq(hit(2, "Es")))
    steps.search(CandidateQuery.Title("Lalka")) shouldBe Answer.Unknown
  }

  // DE Caligari FilmBühne's "ES (ULRICH SCHAMONI)": IMDb suggests the director its bracket names, his films the answer.
  "A title's closing credit" should "walk the director IMDb suggests by that name, and answer none when it suggests no such director" in {
    val steps = new Steps(directors = Map("ES (ULRICH SCHAMONI)" -> Seq("Ulrich Schamoni"), "ES (JAN NOWAK)" -> Seq("Ulrich Schamoni")),
      walks = Map("Ulrich Schamoni" -> Seq(hit(2, "Es"))))
    steps.search(CandidateQuery.TitleCredit("ES (ULRICH SCHAMONI)")) shouldBe Answer.Known(Seq(hit(2, "Es")))
    steps.search(CandidateQuery.TitleCredit("ES (JAN NOWAK)")) shouldBe Answer.Known(Nil)
    steps.search(CandidateQuery.TitleCredit("ES (ANNA NOWAK)")) shouldBe Answer.Unknown
  }

  "IMDb's suggestions for a title" should "be their first five films found in TMDB, each asked, waiting on any find not answered" in {
    val movies = (1 to 6).map(n => movie(n, s"Film $n"))
    val found  = (1 to 6).map(n => tt(n) -> Some(hit(n, s"Film $n"))).toMap
    new Steps(movies = Map("Film" -> movies), finds = found).search(CandidateQuery.Imdb("Film")) shouldBe
      Answer.Known((1 to 5).map(n => hit(n, s"Film $n")))
    val waiting = new Steps(movies = Map("Film" -> movies), finds = found - tt(2))
    thePoint {
      waiting.search(CandidateQuery.Imdb("Film")) shouldBe Answer.Unknown
      waiting.asked.asScala.toSeq.filter(_.startsWith("found")) shouldBe (1 to 5).map(n => s"found ${tt(n)}")
      new Steps(movies = Map(" " -> movies)).search(CandidateQuery.Imdb(" ")) shouldBe Answer.Known(Nil)
    }
  }

  // Hayakawa's 2025 "Renoir", which TMDB holds no record of, beside Bourdos's 2012 one it holds.
  "The films IMDb lists under a title" should "drop TMDB's when one of them TMDB lacks, that one a fallback candidate" in {
    val movies = Seq(movie(134673, "Renoir"), movie(9900001, "Renoir"))
    val steps  = new Steps(movies = Map("Renoir" -> movies), finds = Map(tt(134673) -> Some(hit(134673, "Renoir")), tt(9900001) -> None))
    val fallback = FallbackIds.ofImdbId(tt(9900001)).get
    steps.search(CandidateQuery.ImdbTitled("Renoir")) shouldBe Answer.Known(Seq(Hit(fallback, "renoir", None, Some(2025), 0.0)))
    val one = new Steps(movies = Map("Renoir" -> movies.take(1)), finds = Map(tt(134673) -> Some(hit(134673, "Renoir"))))
    thePoint {
      one.search(CandidateQuery.ImdbTitled("Renoir")) shouldBe Answer.Known(Seq(hit(134673, "Renoir")))
    }
  }

  it should "read the titles of a suggestion displayed under another, and wait while they are unknown" in {
    val movies = Seq(movie(39814688, "Santiago: The Camino Therapy"))
    val known  = new Steps(movies = Map("Camino dla opornych" -> movies), titles = Map(tt(39814688) -> Seq("Camino dla opornych")),
      finds = Map(tt(39814688) -> Some(hit(1404604, "Compostelle"))))
    known.search(CandidateQuery.ImdbTitled("Camino dla opornych")) shouldBe Answer.Known(Seq(hit(1404604, "Compostelle")))
    new Steps(movies = Map("Camino dla opornych" -> movies)).search(CandidateQuery.ImdbTitled("Camino dla opornych")) shouldBe
      Answer.Unknown
  }

  "the films listed under a title" should "be none for a title that keys to nothing, whatever IMDb suggests" in {
    ComposedSearches.listedUnder("!?", Seq(movie(1, "Es")), _ => None) shouldBe Some(Nil)
  }
}
