package services.cinemas.uk

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which fields of a Savoy event hold what: the venues that type their credits a field over, and the tabs of a box office
 *  that file live shows. */
class SavoyCreditsSpec extends AnyFlatSpec with Matchers {

  import SavoyClient.Credits

  "Credits.read" should "keep a director the venue typed in its own field when the cast and country are typed over" in {
    val read = Credits.read(director = Seq("Kenny Ortega"), year = Seq("Some Other"), cast = Seq("USA"), country = Seq("Bette Midler"))
    read.director shouldBe Seq("Kenny Ortega")
    read.cast shouldBe Seq("Bette Midler")
    read.countries shouldBe Seq("USA")
  }

  it should "read the year field as the director only when no director is typed and the year names no year" in {
    Credits.read(Nil, year = Seq("Kenny Ortega"), cast = Seq("USA"), country = Seq("Bette Midler")).director shouldBe Seq("Kenny Ortega")
    Credits.read(Nil, year = Seq("1993"), cast = Seq("USA"), country = Seq("Bette Midler")).director shouldBe Nil
  }

  it should "not shift a cast that mixes a country with a person" in {
    val read = Credits.read(Seq("D"), Nil, cast = Seq("USA", "Bette Midler"), country = Seq("UK"))
    read.cast shouldBe Seq("USA", "Bette Midler")
    read.countries shouldBe Seq("UK")
  }

  it should "shift an empty cast only beside two or more names none of which is a country" in {
    Credits.read(Nil, Nil, cast = Nil, country = Seq("Bette Midler", "Tom Hanks")).cast shouldBe Seq("Bette Midler", "Tom Hanks")
    Credits.read(Nil, Nil, cast = Nil, country = Seq("Bette Midler")).cast shouldBe Nil
    Credits.read(Nil, Nil, cast = Nil, country = Seq("Bette Midler")).countries shouldBe Seq("Bette Midler")
    Credits.read(Nil, Nil, cast = Nil, country = Seq("USA", "UK")).countries shouldBe Seq("USA", "UK")
    Credits.read(Nil, Nil, cast = Nil, country = Seq("USA", "Tom Hanks")).countries shouldBe Seq("USA", "Tom Hanks")
    Credits.read(Seq("D"), Nil, cast = Seq("Tom Hanks"), country = Seq("Bette Midler", "Meg Ryan")).cast shouldBe Seq("Tom Hanks")
  }

  "SavoyClient.liveShowsFiled" should "read the tabs naming a live performance or the screen, and no link to a programme" in {
    val root = """<html><body>
      <a href="Booking.dll/x.TcsWebTab_1">Theatre</a>
      <a href="Booking.dll/x.TcsWebTab_2">Cinema</a>
      <a href="Booking.dll/x.TcsWebTab_3">Family</a>
      <a href="Booking.dll/x.TcsWebTab_4.TcsProgramme_77">Theatre Night</a>
      </body></html>"""
    val read = new java.util.concurrent.ConcurrentLinkedQueue[String]()
    val filed = SavoyClient.liveShowsFiled(root, "https://v.example/V.dll/", url => { read.add(url); Some(tabPage(url)) })
    import scala.jdk.CollectionConverters.*
    read.asScala.toSeq.sorted shouldBe Seq("https://v.example/V.dll/Booking.dll/x.TcsWebTab_1", "https://v.example/V.dll/Booking.dll/x.TcsWebTab_2")
    filed shouldBe Map("A Panto" -> Seq("Theatre"), "A Film" -> Seq("Cinema"))
  }

  private def tabPage(url: String): String =
    if url.endsWith("TcsWebTab_1") then """<a href="x.TcsProgramme_1">A Panto</a>""" else """<a href="x.TcsProgramme_2">A Film</a>"""
}
