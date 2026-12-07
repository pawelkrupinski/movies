package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class GzipTextSpec extends AnyFlatSpec with Matchers {

  "GzipText" should "round-trip a recorded body exactly and shrink it several-fold" in {
    def fixture(path: String) = java.nio.file.Files.readString(java.nio.file.Paths.get(s"test/resources/fixtures/$path"))
    val bodies = Seq(
      fixture("flicks/www.flicks.us/movie/pans-labyrinth.html"),
      fixture("flicks/www.flicks.co.uk/movie/empire-of-the-sun.html"),
      fixture("cinema-city-plaza/www.cinema-city.pl/filmy/diabel-ubiera-sie-u-prady-2/7795s2r"),
      fixture("curzon/digital-api.curzon.com/ocapi/v1/estate/showtimes-2026-12-07-SOH1-BLO1-CAM1.json"))
    bodies.foreach { body =>
      val stored = GzipText.compress(body)
      GzipText.decompress(stored) shouldBe body
      stored.length should be < body.getBytes(java.nio.charset.StandardCharsets.UTF_8).length / 4
    }
  }

  it should "refuse bytes that are not gzip rather than hand back garbage" in {
    a [java.io.IOException] should be thrownBy GzipText.decompress("<html>not gzip</html>".getBytes)
  }
}
