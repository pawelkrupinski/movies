package services.sharecards

import models.{CardId, CitySlug, ScreeningId}

import tools.{ScratchDirectories, TempDirectories}
import io.prometheus.metrics.model.registry.PrometheusRegistry
import models.{Country, HomeCard}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.{InMemoryReadModelRepository, UnreadableReadModelRepository}
import services.tasks.{HandlerOutcome, InMemoryTaskQueue, Task}
import models.TaskType
import ShareCardTestKit.*
import tools.{CityCardRenderer, MutableClock}

import java.awt.Color
import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.nio.file.Files
import java.time.{Duration, Instant}
import javax.imageio.ImageIO
import ratchets.testsupport.ThePoint.thePoint

class CityCardServiceSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  import CityCardServiceSpec.*

  "A city card" should "draw the city's most widely shown film first, from the cached posters, and be a 1200×630 JPEG" in new Setup {
    // fwide plays at two of Poznań's cinemas, fnarrow at one; fnoposter has nothing cached.
    showAt("fnarrow", "poznan", "Kino Muza")
    showAt("fwide", "poznan", "Kino Muza"); showAt("fwide", "poznan", "Rialto")
    showAt("fnoposter", "poznan", "Rialto")
    cachePoster("fwide", Color.RED); cachePoster("fnarrow", Color.GREEN)
    service.render(Poznan) shouldBe ShareCardMetrics.CityOutcome.Rendered
    val card = ImageIO.read(store.cityCardPath(Poznan.slug).toFile)
    (card.getWidth, card.getHeight) shouldBe (1200, 630)
    val (x0, y0) = CityCardRenderer.tileAt(0)
    val (x1, y1) = CityCardRenderer.tileAt(1)
    near(new Color(card.getRGB(x0 + 180, y0 + 150)), Color.RED) shouldBe true
    near(new Color(card.getRGB(x1 + 180, y1 + 150)), Color.GREEN) shouldBe true
    store.version(store.cityCardPath(Poznan.slug)) shouldBe defined
    store.written(store.cityCardPath(Poznan.slug)) shouldBe Some(clock.instant())
  }

  it should "only move its date when a re-render would draw the same picture" in new Setup {
    cachePoster("fwide", Color.RED); showAt("fwide", "poznan", "Kino Muza")
    service.render(Poznan) shouldBe ShareCardMetrics.CityOutcome.Rendered
    val bytes = Files.readAllBytes(store.cityCardPath(Poznan.slug))
    clock.advance(Duration.ofDays(8))
    service.render(Poznan) shouldBe ShareCardMetrics.CityOutcome.Unchanged
    Files.readAllBytes(store.cityCardPath(Poznan.slug)) shouldBe bytes
    store.written(store.cityCardPath(Poznan.slug)) shouldBe Some(clock.instant())
    series.cityRenderCount("pl", ShareCardMetrics.CityOutcome.Unchanged) shouldBe 1.0
  }

  it should "be drawn without posters for a city showing nothing yet" in new Setup {
    service.render(Poznan) shouldBe ShareCardMetrics.CityOutcome.Rendered
    Files.exists(store.cityCardPath(Poznan.slug)) shouldBe true
  }

  it should "be refused, not written, when the directory has no room for a new file" in new Setup(roomFull = true) {
    service.render(Poznan) shouldBe ShareCardMetrics.CityOutcome.Refused
    Files.exists(store.cityCardPath(Poznan.slug)) shouldBe false
    series.refusedCount("pl", ShareCardStore.Kind.City) shouldBe 1.0
    handler.handle(task(Poznan)) shouldBe HandlerOutcome.Done
  }

  "The backoff waits" should "be the ones the spec assumes" in {
    import scala.jdk.DurationConverters.*
    (CityCardService.FirstFailureRetry.toJava, CityCardService.MaxFailureRetry.toJava) shouldBe (FirstWait, MaxWait)
  }

  "The reaper" should "enqueue the cities with no card first, at most the cap a tick, and never twice" in new Setup(cap = 5) {
    val withCard = Places.take(3)
    withCard.foreach(city => card(city, clock.instant()))
    service.enqueueDue().added shouldBe 5
    val asked = waitingKeys
    asked should have size 5
    asked.intersect(withCard.map(place => CityCardService.dedupKey(place.slug)).toSet) shouldBe empty
    service.enqueueDue().added shouldBe 0 // the same five still wait: duplicates
  }

  it should "give every city in the catalog a card, renders following the queue" in new Setup(cap = 1000) {
    service.enqueueDue().added shouldBe Places.size
    drain(queue).foreach(handler.handle)
    Places.filterNot(city => Files.exists(store.cityCardPath(city.slug))) shouldBe empty
    series.cityCoverageFor("pl") shouldBe 0.0 // published at the tick, before the renders
    service.enqueueDue().added shouldBe 0
    series.cityCoverageFor("pl") shouldBe 1.0
  }

  it should "count a card not rendered for two weeks as missing in the coverage" in new Setup {
    Places.foreach(city => card(city, clock.instant()))
    card(Poznan, clock.instant().minus(Duration.ofDays(15)))
    service.enqueueDue()
    series.cityCoverageFor("pl") shouldBe (Places.size - 1).toDouble / Places.size
  }

  it should "not ask again every tick for a city whose render was refused, backing off until it draws" in new Setup(cap = 1000, roomFull = true) {
    val all = Places.size
    service.enqueueDue().added shouldBe all
    drain(queue).foreach(handler.handle) // every one refused: the directory is over its budget
    service.enqueueDue().added shouldBe 0       // a minute later: each still inside its wait
    clock.advance(Duration.ofMinutes(1)); service.enqueueDue().added shouldBe 0
    clock.advance(FirstWait); service.enqueueDue().added shouldBe all
    drain(queue).foreach(handler.handle) // refused again: the wait doubles
    clock.advance(FirstWait.plusMinutes(1)); service.enqueueDue().added shouldBe 0
    clock.advance(FirstWait); service.enqueueDue().added shouldBe all
    // Room again: the renders draw, and a city with its card is due only at its weekly phase.
    store.room.measured(1, settings.ShareCardStorageBudget(1))
    drain(queue).foreach(handler.handle)
    Places.filterNot(city => Files.exists(store.cityCardPath(city.slug))) shouldBe empty
    clock.advance(MaxWait); service.enqueueDue().added should be < all
  }

  it should "back off a city whose render fails, and never wait longer than the cap" in new Setup(cap = 1000, reads = new UnreadableReadModelRepository) {
    // No read of the screenings has succeeded: every render fails, and the wait doubles each time.
    (1 to 12).foreach(_ => service.render(Poznan) shouldBe ShareCardMetrics.CityOutcome.Failed)
    waitingAfterTick should not contain CityCardService.dedupKey(Poznan.slug)
    clock.advance(MaxWait.minusMinutes(1))
    waitingAfterTick should not contain CityCardService.dedupKey(Poznan.slug)
    clock.advance(Duration.ofMinutes(1))
    waitingAfterTick should contain(CityCardService.dedupKey(Poznan.slug))
  }

  it should "refuse a city with no card before it reads or decodes anything" in new Setup(roomFull = true, reads = new UnreadableReadModelRepository) {
    service.render(Poznan) shouldBe ShareCardMetrics.CityOutcome.Refused
  }

  "A city card's unit of work" should "read the clock once: a reaper tick, and a render the handler runs" in new Setup {
    showAt("fwide", "poznan", "Kino Muza")
    clock.movingEachReadBy(Duration.ofDays(2))
    val before = clock.readCount
    service.enqueueDue()
    clock.readCount - before shouldBe 1
    val beforeRender = clock.readCount
    service.renderIfDue(Poznan.slug)
    clock.readCount - beforeRender shouldBe 1
  }

  "The handler" should "skip a city whose card is not due, and render one that is" in new Setup {
    service.render(Poznan)
    handler.handle(task(Poznan)) shouldBe HandlerOutcome.Skipped // just rendered: its phase has not come round
    clock.advance(Duration.ofDays(8))
    handler.handle(task(Poznan)) shouldBe HandlerOutcome.Done
    handler.handle(Task("t", TaskType.RenderCityCard, "city-card|atlantis", Map(CityCardService.CityKey -> "atlantis"), 0)) shouldBe HandlerOutcome.Skipped
  }

  "The country's home card" should "draw the films shown most widely across all its cities" in new Setup {
    // flocal leads Poznań, fnational plays once in each of three cities.
    showAt("flocal", "poznan", "Kino Muza"); showAt("flocal", "poznan", "Rialto")
    Seq("poznan", "krakow", "warszawa").foreach(city => showAt("fnational", city, s"Kino $city"))
    cachePoster("flocal", Color.GREEN); cachePoster("fnational", Color.RED)
    service.render(Home) shouldBe ShareCardMetrics.CityOutcome.Rendered
    val card     = ImageIO.read(store.root.resolve(HomeCard.ShareImage).toFile)
    val (x0, y0) = CityCardRenderer.tileAt(0)
    near(new Color(card.getRGB(x0 + 180, y0 + 150)), Color.RED) shouldBe true
  }

  it should "be drawn at the first tick, then again once every two weeks" in new Setup(cap = 1000) {
    val rendered = collection.mutable.Buffer.empty[Instant]
    (1 to 8 * 7 * 24).foreach { _ =>
      service.enqueueDue()
      drain(queue).foreach { t =>
        if t.dedupKey == CityCardService.dedupKey(HomeCard.Slug) then rendered += clock.instant()
        card(CardPlace(CitySlug(t.payload(CityCardService.CityKey)), ""), clock.instant())
      }
      clock.advance(Duration.ofHours(1))
    }
    rendered.head shouldBe T0
    val gaps = rendered.tail.zip(rendered.tail.tail).map { case (earlier, later) => Duration.between(earlier, later) }
    thePoint { gaps.toSet shouldBe Set(Duration.ofDays(14)) }
  }

  "The weekly spread" should "re-render every city exactly once a week, evenly across the days" in {
    // The US catalog, ~2,000 cities, every card rendered at the same instant (a cold start just
    // done): a burst it must NOT repeat. Hourly ticks over the next week; a claimed render stamps
    // the card's mtime, as `render` does.
    val clock   = new MutableClock(T0)
    val store   = tempStore(tempDirectory)
    val queue   = new InMemoryTaskQueue
    val country = Country.UnitedStates
    val service = serviceFor(country, store, new InMemoryReadModelRepository, queue, ShareCardMetrics.noop, clock)
    CardPlace.all(country).foreach(place => card(store, place, T0))
    val renders = collection.mutable.Buffer.empty[(String, Instant)]
    (1 to 7 * 24).foreach { _ =>
      clock.advance(Duration.ofHours(1))
      service.enqueueDue().added should be <= CityCardService.MaxEnqueuePerTick
      drain(queue).foreach { t =>
        val slug = t.payload(CityCardService.CityKey)
        renders += slug -> clock.instant()
        store.touch(store.cityCardPath(CitySlug(slug)), clock.instant())
      }
    }
    renders.map(_._1).groupBy(identity).values.map(_.size).toSet shouldBe Set(1)
    (renders.map(_._1).toSet - HomeCard.Slug.value) shouldBe country.cities.map(_.slug.value).toSet
    val perDay = renders.groupBy { case (_, at) => Duration.between(T0, at).minusHours(1).toDays }.values.map(_.size)
    val mean   = country.cities.size / 7.0
    thePoint {
      perDay.foreach(n => n.toDouble shouldBe mean +- mean * 0.2)
    }
  }
}

object CityCardServiceSpec {
  val Poznan: CardPlace      = CardPlace.of(Country.Poland.bySlug(CitySlug("poznan")))
  val Home: CardPlace        = CardPlace.home(Country.Poland)
  val Places: Seq[CardPlace] = CardPlace.all(Country.Poland)

  /** A missed render's first wait and its cap ([[CityCardService.FirstFailureRetry]], `MaxFailureRetry`). */
  val FirstWait: Duration = Duration.ofMinutes(10)
  val MaxWait: Duration   = Duration.ofHours(6)

  /** `country`'s city cards over `reader`'s screenings, wired as `ShareCardWiring` wires them. */
  def serviceFor(country: Country, store: ShareCardStore, reader: services.readmodel.ReadModelReader, queue: InMemoryTaskQueue,
      metrics: ShareCardMetrics, clock: java.time.Clock, cap: Int = CityCardService.MaxEnqueuePerTick): CityCardService =
    new CityCardService(CardPlace.all(country), store, new CityCardWriter(store, new CityFilms(reader, country.cities.iterator.map(_.slug).toSet),
      tools.CityCardRenderer.Brand(country.brandName, country.shareHost, country.filmwebEnabled), metrics), queue, metrics, clock,
      maxEnqueuePerTick = cap, schedule = CityCardService.schedule)

  def near(c: Color, target: Color, tol: Int = 40): Boolean =
    math.abs(c.getRed - target.getRed) <= tol && math.abs(c.getGreen - target.getGreen) <= tol && math.abs(c.getBlue - target.getBlue) <= tol

  /** An existing city card, last rendered at `at`. */
  def card(store: ShareCardStore, city: CardPlace, at: Instant): Unit = {
    Files.write(store.cityCardPath(city.slug), Array[Byte](1))
    store.touch(store.cityCardPath(city.slug), at)
  }

  class Setup(cap: Int = CityCardService.MaxEnqueuePerTick, roomFull: Boolean = false,
              reads: InMemoryReadModelRepository = new InMemoryReadModelRepository) {
    val series    = new ShareCardMetrics.Series(Seq("pl"), new PrometheusRegistry)
    val metrics   = series.forCountry("pl")
    val store     = {
      val dir = TempDirectories.create("share-cards-")
      val room = if roomFull then new ShareCardRoom(0L, () => Long.MaxValue, metrics.refused) else ShareCardRoom.Unlimited
      room.measured(2, settings.ShareCardStorageBudget(1))
      val s = new ShareCardStore(dir, room)
      assert(s.usable); s
    }
    val clock     = new MutableClock(T0)
    val queue     = new InMemoryTaskQueue
    val readModel = reads
    val service   = serviceFor(Country.Poland, store, readModel, queue, metrics, clock, cap)
    val handler   = new RenderCityCardWork(service)

    def card(city: CardPlace, at: Instant): Unit = CityCardServiceSpec.card(store, city, at)
    def task(city: CardPlace): Task = Task("t", TaskType.RenderCityCard, CityCardService.dedupKey(city.slug), Map(CityCardService.CityKey -> city.slug.value), 0)

    def showAt(filmId: String, city: String, cinema: String): Unit =
      readModel.upsertScreening(screening(models.CardId(filmId), city).copy(_id = ScreeningId(s"$filmId|$city|$cinema"), cinema = cinema))

    /** A poster in the film cards' poster cache, as the film card's render leaves it. */
    def cachePoster(filmId: String, colour: Color): Unit = {
      val image = new BufferedImage(420, 630, BufferedImage.TYPE_INT_RGB)
      val g = image.createGraphics(); g.setColor(colour); g.fillRect(0, 0, 420, 630); g.dispose()
      val out = new ByteArrayOutputStream(); ImageIO.write(image, "jpg", out)
      store.writeAtomically(store.posterPath(CardId(filmId)), out.toByteArray, s"poster-$filmId")
    }

    /** The keys a reaper tick leaves waiting, taken off the queue. */
    def waitingAfterTick: Set[String] = { service.enqueueDue(); drain(queue).map(_.dedupKey).toSet }

    /** The keys of the waiting tasks, left waiting. */
    def waitingKeys: Set[String] = {
      val tasks = drain(queue)
      tasks.foreach(t => queue.enqueue(t.taskType, t.dedupKey, t.payload, submittedAt = T0))
      tasks.map(_.dedupKey).toSet
    }
  }
}
