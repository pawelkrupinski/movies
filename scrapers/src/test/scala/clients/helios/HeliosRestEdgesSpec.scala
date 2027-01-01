package clients.helios

import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.pl.HeliosRest

/** The edges of the REST bodies' mapping that the recorded ones do not reach: a screening that states no release, and the
 *  age certificate's choices between symbol, value and description (Helios's "no restriction" marks are no rating). */
class HeliosRestEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private def ageRating(rating: String): Option[String] =
    HeliosRest.parseApiMovieBody(s"""{"title":"T","ratings":[$rating]}""").value.ageRating

  "HeliosRest.parseApiScreenings" should "give a screening that states no release an empty one" in {
    val body = """[{"id":"s1","movieId":"m1","screenId":"c1","timeFrom":"2026-06-07T11:45:00+02:00"}]"""
    HeliosRest.parseApiScreenings(body)("s1").release shouldBe ""
  }

  "HeliosRest.parseEventScreenings" should "give an event that states no release an empty one" in {
    val body = """[{"screeningId":"e1","screenId":"c1","timeFrom":"2026-06-07T11:45:00+02:00","items":[{"movieId":"m1"}]}]"""
    HeliosRest.parseEventScreenings(body)("e1").release shouldBe ""
  }

  "HeliosRest.parseApiMovieBody's age rating" should "take the symbol, else the value when the symbol is blank" in {
    ageRating("""{"symbol":"15","value":"12"}""") shouldBe Some("15")
    ageRating("""{"symbol":"","value":"12"}""") shouldBe Some("12")
    ageRating("""{"value":"12"}""") shouldBe Some("12")
  }

  it should "state none when neither the symbol nor the value says anything" in {
    ageRating("""{"symbol":"","value":""}""") shouldBe None
    ageRating("""{"description":"od lat 15"}""") shouldBe None
  }

  it should "state none for the no-restriction marks: the symbol 0, or the description b.o. in any case" in {
    ageRating("""{"symbol":"0"}""") shouldBe None
    ageRating("""{"symbol":"0","description":"od lat 15"}""") shouldBe None
    ageRating("""{"symbol":"7","description":"b.o."}""") shouldBe None
    ageRating("""{"symbol":"7","description":" B.O. "}""") shouldBe None
  }

  it should "keep a rating the description does not call no restriction, or does not state" in {
    ageRating("""{"symbol":"7","description":"od lat 7"}""") shouldBe Some("7")
    ageRating("""{"symbol":"7"}""") shouldBe Some("7")
  }
}
