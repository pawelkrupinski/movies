package clients.kinoteka

import clients.tools.{FakeHttpFetch, FixtureFile}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.pl.KinotekaClient
import services.movies.SingleCountryNormalizer.titleNormalizer

/** How [[KinotekaClient.parseDetail]] picks a film page's synopsis, over recorded pages (one edited where noted). */
class KinotekaDetailEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {
  private def page(slug: String) = FixtureFile.read(s"test/resources/fixtures/kinoteka/kinoteka.pl/film/$slug")
  private val Event   = page("kolor-purpury-kinoteka-jest-kobieta-portret-w-kostiumie")
  private val Regular = page("dzien-objawienia")

  "KinotekaClient.parseDetail" should "keep an event page's prose before its agenda, as paragraphs" in {
    val synopsis = KinotekaClient.parseDetail(Event).synopsis.value
    synopsis should startWith ("Maltretowana przez męża")
    synopsis should include (".\n\nKolor purpury, na podstawie")
    synopsis should endWith ("najlepszy film roku.")
    synopsis should not include "Harmonogram"
  }

  it should "fall back to the page's description when the body is missing or too short, and to none when that is short too" in {
    val noBody = Regular.replace("mce-content-body", "other-body")
    KinotekaClient.parseDetail(noBody).synopsis.value should startWith ("Kino Kinoteka – sprawdź nasz repertuar")
    val shortBody = Regular.replaceFirst("(?s)(<div class=\"mce-content-body[^>]*>).*?</div>", "$1<p>Za krótki opis.</p></div>")
    KinotekaClient.parseDetail(shortBody).synopsis.value should startWith ("Kino Kinoteka – sprawdź")
    val nothing = noBody.replaceFirst("og:description\" content=\"[^\"]*\"", "og:description\" content=\"Krótko\"")
    KinotekaClient.parseDetail(nothing).synopsis shouldBe None
  }

  it should "keep the film's own description over the page's" in {
    KinotekaClient.parseDetail(Regular).synopsis.value should startWith ("Prezenterka pogody")
  }

  "KinotekaClient" should "name its detail group" in {
    new KinotekaClient(new FakeHttpFetch("kinoteka"), titles = titleNormalizer).detailGroup shouldBe "kinoteka"
  }
}
