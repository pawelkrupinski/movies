package services.cinemas.common

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDate

/** The edges of [[FlicksDayPage.slimmed]] and the card reads, over the recorded Odeon Norwich day (2026-07-11) cut or
 *  edited where the page's own markup is: a truncated page, a card with an empty blob, a zero runtime. */
class FlicksDaySlimEdgesSpec extends AnyFlatSpec with Matchers {
  private val Uk   = FlicksMarket.UnitedKingdom
  private val Day  = LocalDate.of(2026, 7, 11)
  private val Page = clients.tools.FixtureFile.read(
    "test/resources/fixtures/flicks/www.flicks.co.uk/cinema/sessions/odeon-cinema-norwich/2026-07-11.html")
  private val Blob = " data-eventjson=\""

  "slimmed" should "keep the tail of a page cut inside an icon" in {
    val cut = Page.take(Page.indexOf("<svg") + "<svg><use xlink".length)
    FlicksDayPage.slimmed(cut) shouldBe cut
  }

  it should "keep the tail of a page cut inside a blob's value" in {
    val cut = Page.take(Page.indexOf(Blob) + Blob.length + 12)
    FlicksDayPage.slimmed(cut) should endWith (cut.takeRight(Blob.length + 12))
  }

  it should "keep a blob before any card, and keep reading after it" in {
    val html = "<div" + Blob + "early\"></div>" + Page
    FlicksDayPage.slimmed(html) should startWith ("<div" + Blob + "early\"></div><")
  }

  it should "keep the next blob of a card whose first one is empty, then drop the rest" in {
    val first = Page.indexOf(Blob)
    val end   = Page.indexOf('"', first + Blob.length)
    val empty = Page.take(first + Blob.length) + Page.drop(end)
    val kept  = Blob.r.findAllMatchIn(FlicksDayPage.slimmed(empty)).size
    // the card's emptied first blob and its next, non-empty, one: two; every other card keeps one
    kept shouldBe Blob.r.findAllMatchIn(FlicksDayPage.slimmed(Page)).size + 1
  }

  it should "read an icon that holds a blob or a card opening as an icon" in {
    val at    = Page.indexOf("<svg>", Page.indexOf("</article>"))
    val plain = FlicksDayPage.slimmed(Page)
    for inside <- Seq(Blob + "zz\"", "<article") do {
      val withInside = Page.take(at) + "<svg><path" + inside + "></path></svg>" + Page.drop(at)
      FlicksDayPage.slimmed(withInside) shouldBe plain
    }
  }

  it should "keep a card's opening, or a blob, that starts where an icon ends" in {
    FlicksDayPage.slimmed("<p>a</p><svg>x</svg><article>b</article>") shouldBe "<p>a</p><article>b</article>"
    FlicksDayPage.slimmed("<article><svg>x</svg>" + Blob + "v\"></article>") shouldBe "<article>" + Blob + "v\"></article>"
  }

  "parseDay" should "read a zero runtime as none" in {
    val zero  = Page.replace(">90 mins<", ">0 mins<")
    val slots = FlicksDayPage.parseDay(zero, Day, Uk)
    slots.filter(_.slug == "minions-3").flatMap(_.runtimeMinutes) shouldBe empty
    slots.flatMap(_.runtimeMinutes) should not be empty
  }

  it should "read a session's time off its option label when the page prints no time beside it" in {
    val untimed = Page.replaceAll("""(<span class="times-calendar-times__el__time"[^>]*>)[^<]*""", "$1")
    FlicksDayPage.parseDay(untimed, Day, Uk) shouldBe FlicksDayPage.parseDay(Page, Day, Uk)
  }
}
