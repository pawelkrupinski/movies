package clients.kino_palacowe

import clients.tools.FakeHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.pl.KinoPalacoweClient
import services.movies.SingleCountryNormalizer.titleNormalizer

/** The shapes of the film page's trailer anchor, genre marker and the listing lead's prose runtime that the recorded pages
 *  (one anchor shape, one spacing) do not all show, over plain values: a page may put other attributes before or between
 *  the anchor's class and href, write the link with http or without www, space the genre and the runtime's words more
 *  widely, or state hours without the noun's ending. */
class KinoPalacoweShapesSpec extends AnyFlatSpec with Matchers {

  private val client = new KinoPalacoweClient(new FakeHttpFetch("kino-palacowe"), titles = titleNormalizer)

  private val Watch = Some("https://www.youtube.com/watch?v=dQw4w9WgXcQ")

  "KinoPalacoweClient.parseTrailer" should "read the anchor whatever attributes come before its class" in {
    client.parseTrailer("""<a id="x" class="gallery__movie" href="https://www.youtube.com/watch?v=dQw4w9WgXcQ">""") shouldBe Watch
  }

  it should "read the anchor whatever attributes sit between its class and href" in {
    client.parseTrailer("""<a class="gallery__movie" data-fancybox="g" href="https://www.youtube.com/watch?v=dQw4w9WgXcQ">""") shouldBe Watch
  }

  it should "read an http link" in {
    client.parseTrailer("""<a class="gallery__movie" href="http://www.youtube.com/watch?v=dQw4w9WgXcQ">""") shouldBe Watch
  }

  it should "read a link without www" in {
    client.parseTrailer("""<a class="gallery__movie" href="https://youtube.com/watch?v=dQw4w9WgXcQ">""") shouldBe Watch
  }

  it should "read nothing from a YouTube link outside the gallery's anchor" in {
    client.parseTrailer("""<a class="footer__link" href="https://www.youtube.com/watch?v=dQw4w9WgXcQ">""") shouldBe None
  }

  "KinoPalacoweClient.parseGenres" should "read a genre after a wider gap than one space" in {
    client.parseGenres("Gatunek:  dramat.<br>") shouldBe Seq("Dramat")
  }

  "KinoPalacoweClient.runtimeFromProse" should "add the hours and the minutes of the lead's sentence" in {
    KinoPalacoweClient.runtimeFromProse("Czas trwania: 1 godzina i 56 minut") shouldBe Some(116)
  }

  it should "read every ending of the hours' noun, and none at all" in {
    KinoPalacoweClient.runtimeFromProse("Czas trwania: 2 godziny 5 minut") shouldBe Some(125)
    KinoPalacoweClient.runtimeFromProse("Czas trwania: 2 godzin 5 minut") shouldBe Some(125)
    KinoPalacoweClient.runtimeFromProse("Czas trwania: 2 godzinach 5 minut") shouldBe Some(125)
  }

  it should "read the minutes after a wider gap than one space following the joining i" in {
    KinoPalacoweClient.runtimeFromProse("Czas trwania: 1 godzina i  56 minut") shouldBe Some(116)
  }

  it should "read minutes alone, and none from a sentence stating no runtime or no plausible one" in {
    KinoPalacoweClient.runtimeFromProse("Czas trwania: 95 minut") shouldBe Some(95)
    KinoPalacoweClient.runtimeFromProse("Czas trwania: 10 godzin 20 minut") shouldBe None
    KinoPalacoweClient.runtimeFromProse("Czas trwania: 5 minut") shouldBe None
  }
}
