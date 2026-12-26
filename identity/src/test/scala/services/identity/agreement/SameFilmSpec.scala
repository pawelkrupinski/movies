package services.identity.agreement

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Film

/** [[SameFilm]]: when two databases' records are one film, held apart, or a vote for another entry. */
class SameFilmSpec extends AnyFlatSpec with Matchers {
  private def film(title: String, year: Option[Int] = None, directors: Option[Seq[String]] = None, runtime: Option[Int] = None) =
    Film(title, year = year, directors = directors, runtime = runtime)
  private def record(title: String, ids: Map[String, String] = Map.empty, year: Option[Int] = None,
                     directors: Option[Seq[String]] = None, runtime: Option[Int] = None) =
    SourceRecord(film(title, year, directors, runtime), ids)

  "Records sharing a cross-id" should "be the same film whatever their facts say, and never held apart" in {
    val a = record("Alpha", Map("imdb" -> "tt1"), Some(1990), Some(Seq("Jan Kowalski")))
    val b = record("Beta", Map("imdb" -> "tt1", "rt" -> "9"), Some(2020), Some(Seq("Piotr Nowak")))
    SameFilm.sameFilm(a, b) shouldBe true
    SameFilm.apart(a, b) shouldBe false
  }

  "Records with other ids for one database" should "share none" in {
    SameFilm.sameFilm(record("Alpha", Map("imdb" -> "tt1")), record("Beta", Map("imdb" -> "tt2"))) shouldBe false
    SameFilm.sameFilm(record("Alpha", Map("imdb" -> "tt1")), record("Beta", Map("tmdb" -> "1"))) shouldBe false
  }

  "A record joining records" should "need one of them its film and none held apart" in {
    val picked = record("Alpha", Map("imdb" -> "tt1"))
    val stranger = record("Gamma")
    val apartRecord = record("Delta", year = Some(1990))
    SameFilm.joins(Nil, picked) shouldBe false
    SameFilm.joins(Seq(picked), picked) shouldBe true
    SameFilm.joins(Seq(picked, stranger), picked) shouldBe true
    SameFilm.joins(Seq(stranger), picked) shouldBe false
    SameFilm.joins(Seq(record("Alpha", year = Some(2000)), record("Alpha", year = Some(2020))), record("Alpha", year = Some(2000))) shouldBe false
    SameFilm.joins(Seq(picked, apartRecord), record("Zeta", Map("imdb" -> "tt1"), Some(2020))) shouldBe false
  }

  "Films" should "be equivalent by a shared title, within a year of each other" in {
    SameFilm.equivalent(film("Klondike", Some(2022)), film("Klondike", Some(2022))) shouldBe true
    SameFilm.equivalent(film("Klondike", Some(2022)), film("Klondike", Some(2023))) shouldBe true
    SameFilm.equivalent(film("Klondike", Some(2022)), film("Klondike", Some(2024))) shouldBe false
    SameFilm.equivalent(film("Klondike"), film("Other")) shouldBe false
  }

  "Titles with no letters" should "never make two films one" in {
    SameFilm.equivalent(film("???"), film("!!!")) shouldBe false
  }

  "Films titled in two languages" should "be one by their director, year and a shared word of four letters" in {
    val director = Some(Seq("Ang Lee"))
    SameFilm.equivalent(film("Nuit Rouge", Some(2000), director), film("Blanche Nuit", Some(2000), director)) shouldBe true
    SameFilm.equivalent(film("Nuit Rouge", Some(2000), director), film("Blanche Nuit", Some(2001), director)) shouldBe false
    SameFilm.equivalent(film("Nuit Rouge", None, director), film("Blanche Nuit", None, director)) shouldBe false
    SameFilm.equivalent(film("Nuit Rouge", Some(2000), director), film("Blanche Nuit", Some(2000), Some(Seq("Jan Kowalski")))) shouldBe false
    SameFilm.equivalent(film("Mon Ami", Some(2000), director), film("Mon Dieu", Some(2000), director)) shouldBe false
  }

  "Films with Latin-script directors who are other people" should "be held apart, unless respelled in the same year and running time" in {
    def with_(director: String, year: Option[Int] = Some(2000), runtime: Option[Int] = Some(100)) = film("Alpha", year, Some(Seq(director)), runtime)
    SameFilm.equivalent(with_("Jan Kowalski"), with_("Piotr Nowak")) shouldBe false
    SameFilm.equivalent(with_("Jan Kowalski"), with_("Jan Kowalski")) shouldBe true
    SameFilm.equivalent(with_("Andriej Konczałowski"), with_("Andrei Konchalovsky", runtime = Some(102))) shouldBe true
    SameFilm.equivalent(with_("Andriej Konczałowski"), with_("Andrei Konchalovsky", runtime = Some(103))) shouldBe false
    SameFilm.equivalent(with_("Andriej Konczałowski"), with_("Andrei Konchalovsky", runtime = None)) shouldBe false
    SameFilm.equivalent(with_("Andriej Konczałowski", runtime = None), with_("Andrei Konchalovsky")) shouldBe false
    SameFilm.equivalent(with_("Andriej Konczałowski", year = None), with_("Andrei Konchalovsky", year = None)) shouldBe false
    SameFilm.equivalent(with_("Andriej Konczałowski"), with_("Andrei Konchalovsky", year = Some(2001))) shouldBe false
  }

  "A director in another script" should "hold no film apart, nor does one credited nobody" in {
    def with_(directors: Option[Seq[String]]) = film("Alpha", Some(2000), directors)
    SameFilm.equivalent(with_(Some(Seq("Jan Kowalski"))), with_(Some(Seq("Андрей Тарковский")))) shouldBe true
    SameFilm.equivalent(with_(Some(Seq("Jan Kowalski"))), with_(Some(Nil))) shouldBe true
    SameFilm.equivalent(with_(Some(Seq("Jan Kowalski"))), with_(None)) shouldBe true
  }

  "A vote" should "name another entry only against takers that date and credit nothing, by their IMDb or TMDB id" in {
    val vote = record("Alpha", Map("imdb" -> "tt2"))
    SameFilm.votesAnotherEntry(Nil, vote) shouldBe false
    SameFilm.votesAnotherEntry(Seq(record("Alpha", Map("imdb" -> "tt1"))), vote) shouldBe true
    SameFilm.votesAnotherEntry(Seq(record("Alpha", Map("imdb" -> "tt2"))), vote) shouldBe false
    SameFilm.votesAnotherEntry(Seq(record("Alpha", Map("tmdb" -> "7"))), record("Alpha", Map("tmdb" -> "8"))) shouldBe true
    SameFilm.votesAnotherEntry(Seq(record("Alpha", Map("rt" -> "7"))), record("Alpha", Map("rt" -> "8"))) shouldBe false
    SameFilm.votesAnotherEntry(Seq(record("Alpha", Map("imdb" -> "tt1"))), record("Alpha")) shouldBe false
    SameFilm.votesAnotherEntry(Seq(record("Alpha", Map("imdb" -> "tt1"), year = Some(2000))), vote) shouldBe false
    SameFilm.votesAnotherEntry(Seq(record("Alpha", Map("imdb" -> "tt1"), directors = Some(Seq("Ang Lee")))), vote) shouldBe false
    SameFilm.votesAnotherEntry(Seq(record("Alpha", Map("imdb" -> "tt1"), directors = Some(Nil))), vote) shouldBe true
    SameFilm.votesAnotherEntry(Seq(record("Alpha", Map("imdb" -> "tt1")), record("Alpha")), vote) shouldBe true
    SameFilm.votesAnotherEntry(Seq(record("Alpha", Map("imdb" -> "tt1")), record("Beta", year = Some(1999))), vote) shouldBe false
  }
}
