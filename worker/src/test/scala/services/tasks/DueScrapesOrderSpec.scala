package services.tasks

import java.time.Instant

import scala.concurrent.duration.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Which venues a tick takes, and in what order, from the stamps already read. */
class DueScrapesOrderSpec extends AnyFlatSpec with Matchers {
  private val now    = Instant.parse("2026-12-01T10:00:00Z")
  private val window = new DueWindow(1.hour)
  private def row(key: String, ago: Option[Duration]) = DueScrapes.Row(key, s"name $key", ago.map(d => now.minusMillis(d.toMillis)))

  "The due venues" should "come oldest-fetched first, never-fetched ahead of all" in {
    val rows = Seq(row("b", Some(3.hours)), row("a", Some(5.hours)), row("z", None), row("c", Some(3.hours)))
    DueScrapes.due(rows, _ => false, window, now).map(_._1) shouldBe Vector("z", "a", "b", "c")
  }

  it should "leave out a venue still inside its window or mid-scrape" in {
    val rows = Seq(row("fresh", Some(1.minute)), row("busy", Some(5.hours)), row("ready", Some(5.hours)))
    DueScrapes.due(rows, _ == "name busy", window, now) shouldBe Vector(("ready", "name ready"))
  }
}
