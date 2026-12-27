package services.identity.agreement

import models.{Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.agreement.AgreementEvidence.Tmdb
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, PosterHash, PosterQuestion, Question}

/** What a cluster's venue posters come to against its candidates' ([[PosterReading.distancesOver]]), and which posters it asks for. */
class PosterReadingSpec extends AnyFlatSpec with Matchers with LalkaPoster {
  private val other = "https://kino.example/lalka-other.jpg"
  private val records = Map(TmdbId(1001) -> Film("Lalka", year = Some(2026)), TmdbId(1002) -> Film("Lalka", year = Some(1968)))
  private def lalka(title: String = "Lalka", poster: Option[String] = Some(venuePoster)): Listing =
    FilmTable.listing(Multikino, title).copy(poster = poster)
  private def film(id: Int) = TmdbId(id)

  private type Read = (Answer[Seq[Map[TmdbId, Option[Int]]]], Set[Question])
  private def read(posters: HeldPosters, showing: Seq[Listing], also: Option[TmdbId] = None, tmdb: Tmdb = Tmdb.Present,
                   candidates: Seq[TmdbId] = Seq(film(1001), film(1002))): Read =
    HeldAnswers.decided[HeldAnswers.Key[?], Read] {
      case key: PosterKeys.PosterKey[?] => key.readFrom(posters)
      case _: HeldAnswers.Attempted     => false
      case key: HeldLookups.Record      => Answer.Known(records.get(key.id))
    }(held => PosterReading.distancesOver(held, tmdb, showing, also)(candidates))

  private val hashed = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(3)), 1002 -> Seq(PosterHash(-1L))))
  private def keys(read: Read): Option[Set[TmdbId]] = read._1.answered.map(_.flatMap(_.keySet).toSet)

  "a venue poster hashed" should "be read as the films' nearest posters, nothing asked" in {
    val (answer, asked) = read(hashed, Seq(lalka()))
    (answer.answered.map(_.map(_.get(film(1001)))), asked) shouldBe ((Some(Seq(Some(Some(3)))), Set.empty))
  }

  "a poster answered but stale" should "be asked again, and read as it was" in {
    val stale = Set[PosterQuestion](PosterQuestion.Venue(venuePoster))
    val (answer, asked) = read(new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(3)), 1002 -> Nil), stale = stale), Seq(lalka()))
    (keys((answer, asked)), asked) shouldBe ((Some(Set(film(1001), film(1002))), Set[Question](Question.Poster(PosterQuestion.Venue(venuePoster)))))
    val films = Set[PosterQuestion](PosterQuestion.Film(film(1002)))
    read(new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(3)), 1002 -> Nil), stale = films), Seq(lalka()))._2 shouldBe
      Set[Question](Question.Poster(PosterQuestion.Film(film(1002))))
  }

  "a poster not hashed yet" should "hold the reading open, and be asked" in {
    read(new HeldPosters(Map.empty, Map.empty), Seq(lalka())) shouldBe ((Answer.Unknown, Set[Question](Question.Poster(PosterQuestion.Venue(venuePoster)))))
    val two = Seq(lalka(), lalka("Lalka 2D", Some(other)))
    read(new HeldPosters(Map(venuePoster -> Some(shown)), Map.empty), two) shouldBe
      ((Answer.Unknown, Set[Question](Question.Poster(PosterQuestion.Venue(other)))))
    read(new HeldPosters(Map(venuePoster -> Some(shown), other -> Some(shown)), Map(1001 -> Seq(near(3)))), two)._1 shouldBe Answer.Unknown
  }

  "a cluster whose posters are no use" should "read none and ask nothing: no TMDB, no poster hashed" in {
    read(new HeldPosters(Map.empty, Map.empty), Seq(lalka()), tmdb = Tmdb.Absent) shouldBe ((Answer.Known(Nil), Set.empty))
    read(new HeldPosters(Map(venuePoster -> None), Map.empty), Seq(lalka())) shouldBe ((Answer.Known(Nil), Set.empty))
  }

  "the candidates numbering another edition than a listing showing a poster" should "be left out, a listing showing none not asked" in {
    keys(read(hashed, Seq(lalka("Lalka 1968")))) shouldBe Some(Set(film(1002)))
    keys(read(hashed, Seq(lalka("Lalka 1968"), lalka("Lalka 2D", Some(other))))) shouldBe None
    keys(read(new HeldPosters(Map(venuePoster -> Some(shown), other -> Some(shown)), Map(1001 -> Seq(near(3)), 1002 -> Seq(PosterHash(-1L)))),
      Seq(lalka("Lalka 1968"), lalka("Lalka 2D", Some(other))))) shouldBe Some(Set(film(1002)))
    keys(read(hashed, Seq(lalka(), lalka("Lalka 1968", None)))) shouldBe Some(Set(film(1001), film(1002)))
  }

  "the film the families agree on" should "be read beside the candidates, unless it is a fallback source's" in {
    keys(read(new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(3)), 1003 -> Seq(near(1)))), Seq(lalka()), also = Some(film(1003)),
      candidates = Seq(film(1001)))) shouldBe Some(Set(film(1001), film(1003)))
    keys(read(hashed, Seq(lalka()), also = Some(TmdbId(-5)), candidates = Seq(film(1001)))) shouldBe Some(Set(film(1001)))
  }

  "a candidate's poster not hashed yet" should "hold the reading open" in {
    val partial = new HeldPosters(Map(venuePoster -> Some(shown)), Map(1001 -> Seq(near(3))))
    read(partial, Seq(lalka())) shouldBe ((Answer.Unknown, Set[Question](Question.Poster(PosterQuestion.Film(film(1002))))))
  }
}
