package models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A Filmweb page's address and the film id it ends in. */
class FilmwebPagesSpec extends AnyFlatSpec with Matchers {

  "a Filmweb page's film id" should "be the number its address ends in, a film's or a serial's" in {
    FilmwebPages.idOf("https://www.filmweb.pl/film/Popi%C3%B3%C5%82+i+diament-1958-1118") shouldBe Some(FilmwebId(1118))
    FilmwebPages.idOf("https://www.filmweb.pl/serial/Pucio-2026-10016294") shouldBe Some(FilmwebId(10016294))
  }

  it should "be none for a search redirect, or an address ending in no number" in {
    FilmwebPages.idOf("https://www.filmweb.pl/search?query=Fargo") shouldBe None
    FilmwebPages.idOf("https://www.filmweb.pl/film/SomeTitle") shouldBe None
  }

  it should "come back from the address made of it" in {
    FilmwebPages.idOf(FilmwebPages.url(FilmwebId(1118), "film", "Popiół i diament", Some(1958))) shouldBe Some(FilmwebId(1118))
  }
}
