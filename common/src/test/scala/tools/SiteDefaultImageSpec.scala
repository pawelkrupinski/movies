package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A site-wide default image is told from a film's poster by its file NAME alone, as whole words. */
class SiteDefaultImageSpec extends AnyFlatSpec with Matchers {

  "a site default" should "be a file named for a logo, a share image, a placeholder or the like" in {
    Seq(
      "https://kinoteka.pl/img/kinoteka-opengraph.png", "https://bok.pl/logo-bok_2020.jpg", "https://x.pl/a/favicon.ico",
      "https://x.pl/a/placeholder.png", "https://x.pl/a/zaslepka.jpg", "https://x.pl/kino_share.png", "https://x.pl/og-image.png",
      "https://x.pl/no-photo.png", "https://x.pl/nophoto.png", "https://x.pl/page-thumbnail.png", "https://image.bilety24.pl/not-found",
      "https://x.pl/PAN-BILET_1.svg", "https://x.pl/anything.SVG", "https://x.pl/1410/.png", "https://x.pl/LOGO.PNG", "logo.png"
    ).foreach(url => withClue(s"[$url] ")(SiteDefaultImage(url) shouldBe true))
  }

  it should "ignore the query and the fragment, which are no part of the name" in {
    SiteDefaultImage("https://x.pl/logo.png?v=2") shouldBe true
    SiteDefaultImage("https://x.pl/logo.png#top") shouldBe true
    SiteDefaultImage("https://x.pl/poster.jpg?name=logo") shouldBe false
    SiteDefaultImage("https://x.pl/poster.jpg#logo") shouldBe false
    SiteDefaultImage("https://x.pl/poster.svg?x=1") shouldBe true
  }

  "a film's poster" should "stay one, whatever words its path or its longer words hold" in {
    Seq(
      "https://x.pl/plakat-bez-logotypow.jpg", "https://x.pl/dealer-default/poster.jpg", "https://x.pl/a/sharepoint.jpg",
      "https://x.pl/a/the-logos.jpg", "https://x.pl/logo/film-123.jpg", "https://x.pl/posters/the_godfather.jpg", "https://x.pl/", "", "/", "///"
    ).foreach(url => withClue(s"[$url] ")(SiteDefaultImage(url) shouldBe false))
  }
}
