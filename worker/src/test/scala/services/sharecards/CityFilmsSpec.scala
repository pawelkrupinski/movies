package services.sharecards

import models.CitySlug
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.{InMemoryReadModelRepository, ScreeningRef}
import ShareCardTestKit.*

/** The city cards' film ranking, read once an hour: a render whose read is stale re-reads it, and the others draw from
 *  the last read meanwhile -- never queued behind that whole-`web_screenings` read. */
class CityFilmsSpec extends AnyFlatSpec with Matchers {

  "CityFilms" should "answer from the last read while another render reads web_screenings again" in {
    val bound   = _root_.tools.SpecTimeouts.Io.toMillis
    val entered = new CountDownLatch(1)
    val opened  = new CountDownLatch(1)
    val reads   = new AtomicInteger(0)
    val reader = new InMemoryReadModelRepository {
      override def findAllScreeningRefsChecked(): _root_.tools.ReadOutcome[Seq[ScreeningRef]] = {
        if reads.incrementAndGet() > 1 then { entered.countDown(); opened.await(bound, TimeUnit.MILLISECONDS) }
        super.findAllScreeningRefsChecked()
      }
    }
    val movie = film(id = "fcity01")
    reader.upsertMovie(movie); reader.upsertScreening(screening(movie._id))
    val clock = new _root_.tools.MutableClock(T0)
    val films = new CityFilms(reader, Set(CitySlug("poznan")))
    films.of(CitySlug("poznan"), clock.instant()) shouldBe Vector(movie._id)                        // the first read
    clock.advance(java.time.Duration.ofHours(2))                         // stale
    val rereading = java.util.concurrent.CompletableFuture.runAsync(() => { films.of(CitySlug("poznan"), clock.instant()); () })
    try {
      entered.await(bound, TimeUnit.MILLISECONDS) shouldBe true
      _root_.tools.Answered.at("a render while another re-reads the screenings")(films.of(CitySlug("poznan"), clock.instant())) shouldBe Vector(movie._id)
    } finally { opened.countDown(); rereading.get(bound, TimeUnit.MILLISECONDS) }
  }
}
