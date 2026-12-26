package services.cinemas.uk

import clients.tools.{FakeHttpFetch, FixtureFile}
import models.{CinemaMovie, UkRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.cinemas.uk.SpektrixWire.{Attributes, Event, Instance}

import java.time.LocalDate

/** Mutation-targeted edges of [[SpektrixClient]]: the ICA's recorded "Case 137" event and one of its performances with one
 *  field edited (its attributes, its page, its description), read through `parse` and `filmsOf`. */
class SpektrixParseEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today  = LocalDate.of(2026, 10, 12)
  private val ica    = "test/resources/fixtures/spektrix/system.spektrix.com/ica/api/v3/"
  private val cinema = UkRoster("InstituteOfContemporaryArts")

  private val base: Event = Json.parse(FixtureFile.read(ica + "events.bb5d22a5")).as[Seq[Event]].find(_.name.contains("Case 137")).value
  private val performance: Instance =
    Json.parse(FixtureFile.read(ica + "instances.73eb9555")).as[Seq[Instance]].find(i => i.event.id == base.id && !i.cancelled).value

  private val filmFlag = Seq("attribute_Film")
  private def attributes(texts: (String, String)*): Attributes = Attributes(texts, filmFlag)

  /** The one film `base` edited by `change` reads as, its performance unchanged. */
  private def read(change: Event => Event): Option[CinemaMovie] = SpektrixClient.parse(Seq(change(base)), Seq(performance), cinema, today).headOption
  private def withAttributes(texts: (String, String)*) = read(_.copy(attributes = attributes(texts*)))
  private def eventNamed(attributes: Attributes) = base.copy(attributes = attributes)

  "SpektrixClient" should "key its source by host and client, with the venue after a hash" in {
    def key(venue: Option[String]) = new SpektrixClient(new FakeHttpFetch("spektrix"), "ica", cinema, today, venue).sourceKey
    key(None) shouldBe Some("system.spektrix.com/ica")
    key(Some("Hyde Park")) shouldBe Some("system.spektrix.com/ica#Hyde Park")
  }

  it should "fetch from the box office's host only" in {
    new SpektrixClient(new FakeHttpFetch("spektrix"), "ica", cinema, today).scrapeHosts shouldBe Set("system.spektrix.com")
  }

  it should "name a room by the performance's venue attribute only when that is no more than the venue itself" in {
    def roomOf(venue: Option[String]) =
      SpektrixClient.parse(Seq(base), Seq(performance.copy(attributes = Attributes(Seq("attribute_Venue" -> "The ICA"), Nil))), cinema, today, venue)
        .flatMap(_.showtimes).flatMap(_.room).headOption
    roomOf(None) shouldBe Some("The ICA")
    roomOf(Some("the ica")) shouldBe None
  }

  it should "take a trailer only when it is a link, and a page only when it is a link" in {
    withAttributes("attribute_TrailerLink" -> "ftp://trailers.example/x", "attribute_VideoURL" -> "HTTPS://trailers.example/y").value.trailerUrl shouldBe Some("HTTPS://trailers.example/y")
    withAttributes("attribute_TrailerLink" -> "ftp://trailers.example/x").value.trailerUrl shouldBe None
    read(_.copy(webUrl = Some("ftp://box.example/e"))).value.filmUrl shouldBe None
    read(_.copy(webUrl = Some("https://box.example/e"))).value.filmUrl shouldBe Some("https://box.example/e")
  }

  "SpektrixClient.filmsOf" should "take an event whose film number is all digits, and no other number, as a film" in {
    def filmed(number: String) = SpektrixClient.filmsOf(Seq(eventNamed(Attributes(Seq("attribute_EDIFilmNumber" -> number), Nil)))).size
    filmed("12345") shouldBe 1
    filmed(" 678 ") shouldBe 1
    filmed("N/A") shouldBe 0
  }

  it should "take a true flag naming a film, but only one of the box office's own attributes" in {
    def filmed(flag: String) = SpektrixClient.filmsOf(Seq(eventNamed(Attributes(Nil, Seq(flag))))).size
    filmed("attribute_EventCinema") shouldBe 1
    filmed("film") shouldBe 0
  }

  "the synopsis" should "be what follows a Synopsis heading, one paragraph a line, even a heading on the first line" in {
    read(_.copy(description = Some("Synopsis:\nA story.\nIts end."))).value.synopsis shouldBe Some("A story.\nIts end.")
    read(_.copy(description = Some("Cast: A, B\nSynopsis:\nA story."))).value.synopsis shouldBe Some("A story.")
  }

  it should "be what follows the facts sheet heading a description, none when nothing follows it" in {
    read(_.copy(description = Some("Director: A\nCountry: UK\n\nThe film's words."))).value.synopsis shouldBe Some("The film's words.")
    read(_.copy(description = Some("Director: A\nCountry: UK"))).value.synopsis shouldBe None
  }

  it should "be a description with no heading and no facts sheet as it is written" in {
    read(_.copy(description = Some("One.\r\nTwo."))).value.synopsis shouldBe Some("One.\r\nTwo.")
  }

  "the director and year attributes" should "be read the other way round when the director is a bare year and no year is stated" in {
    val flipped = withAttributes("attribute_Director" -> "2021").value
    (flipped.director, flipped.movie.releaseYear) shouldBe ((Nil, Some(2021)))
    val swapped = withAttributes("attribute_Director" -> "2021", "attribute_Year" -> "Denis Villeneuve").value
    (swapped.director, swapped.movie.releaseYear) shouldBe ((Seq("Denis Villeneuve"), Some(2021)))
  }

  it should "leave a year attribute that names someone no director" in {
    val named = withAttributes("attribute_Year" -> "Denis Villeneuve").value
    (named.director, named.movie.releaseYear) shouldBe ((Nil, None))
  }

  "SpektrixClient.runtimeIn" should "accept a figure up to ten hours" in {
    SpektrixClient.runtimeIn("600") shouldBe Some(600)
    SpektrixClient.runtimeIn("601") shouldBe None
  }
}
