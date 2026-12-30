package services.cinemas.common

import models.Cinema
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A wrapper of a [[PageReader]] answers for its delegate on every member, each unlike the trait's default, so a member
 *  the wrapper kept the default of fails here. */
class DelegatingPageReaderSpec extends AnyFlatSpec with Matchers {

  private val venue  = Cinema.all.head
  private val detail = FilmDetail(synopsis = Some("A synopsis"), runtimeMinutes = Some(97))

  private object Delegate extends PageReader {
    def ownVenue: Option[Cinema]                       = Some(venue)
    def detailGroup: String                            = "chain-group"
    override def defersTmdbResolution: Boolean         = false
    override def landsOnVenueSlot: Boolean             = false
    override def sharesPage(ref: String): Boolean      = ref == "https://shared/page"
    def fetchFilmDetail(ref: String): Option[FilmDetail] = Option.when(ref == "https://film/1")(detail)
  }

  private object Wrapper extends DelegatingPageReader { protected def reader: PageReader = Delegate }

  "a wrapper of a page reader" should "answer for its delegate on every member" in {
    (Wrapper.ownVenue, Wrapper.detailGroup, Wrapper.defersTmdbResolution, Wrapper.landsOnVenueSlot) shouldBe
      ((Some(venue), "chain-group", false, false))
    (Wrapper.sharesPage("https://shared/page"), Wrapper.sharesPage("https://other")) shouldBe ((true, false))
    (Wrapper.fetchFilmDetail("https://film/1"), Wrapper.fetchFilmDetail("https://film/2")) shouldBe ((Some(detail), None))
  }
}
