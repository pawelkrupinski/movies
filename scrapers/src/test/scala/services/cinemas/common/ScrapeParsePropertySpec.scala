package services.cinemas.common

import models.TimeZones
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties

import java.time.format.DateTimeFormatter
import java.time.{Instant, LocalDate, LocalDateTime, LocalTime}
import java.util.Locale

/** The shared clock, date and runtime readers as codecs: what a page prints for a value reads back as that value,
 *  in every spelling the pages use, and text that is no clock, date or runtime reads as none, never as a throw. */
class ScrapeParsePropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val genTime: Gen[LocalTime] = for  h <- Gen.choose(0, 23); m <- Gen.choose(0, 59)  yield LocalTime.of(h, m)
  // 2020..2035 holds leap days and both DST changes of every zone.
  private val genDate: Gen[LocalDate] = Gen.choose(LocalDate.of(2020, 1, 1).toEpochDay, LocalDate.of(2035, 12, 31).toEpochDay).map(LocalDate.ofEpochDay)
  private val genMinutes: Gen[Int]    = Gen.choose(1, 599)

  private def pad(n: Int): String = f"$n%02d"

  private def clockSpellings(t: LocalTime): Seq[String] = Seq(s"${t.getHour}:${pad(t.getMinute)}", s"${pad(t.getHour)}:${pad(t.getMinute)}", s"seans o ${pad(t.getHour)}:${pad(t.getMinute)} dziś")
  private def dateSpellings(d: LocalDate): Seq[String] = {
    val (y, m, day) = (d.getYear, d.getMonthValue, d.getDayOfMonth)
    Seq(f"$y%04d-$m%02d-$day%02d", f"$day%02d.$m%02d.$y%04d", s"$day.$m.$y", f"$day%02d-$m%02d-$y%04d", f"$day%02d/$m%02d/$y%04d")
  }

  "parseHHmm" should "read the clock the page printed, one- or two-digit hour, inside any text" in {
    forSeeded(genTime)(t => clockSpellings(t).foreach(s => withClue(s)(ScrapeClock.parseHHmm(s) shouldBe Some(t))))
  }

  it should "read no clock where hour or minute is out of range, and never throw" in {
    forSeeded(Gen.zip(Gen.choose(24, 99), Gen.choose(0, 99))) { (h, m) => ScrapeClock.parseHHmm(s"$h:${pad(m)}") shouldBe None }
    forSeeded(Gen.zip(Gen.choose(0, 99), Gen.choose(60, 99))) { (h, m) => ScrapeClock.parseHHmm(s"$h:$m") shouldBe None }
  }

  "meridiemClockIn" should "read a 12-hour clock by its marker back to the 24-hour time, dotted or coloured, any case" in {
    val formatter = DateTimeFormatter.ofPattern("h:mm a", Locale.ENGLISH)
    forSeeded(genTime) { t =>
      val twelve = t.format(formatter)                       // "7:05 PM"
      ScrapeClock.meridiemClockIn(twelve) shouldBe Some(t)
      ScrapeClock.meridiemClockIn(twelve.toLowerCase(Locale.ROOT)) shouldBe Some(t)
      ScrapeClock.meridiemClockIn(twelve.replace(":", ".").replace("PM", "p.m.").replace("AM", "a.m.")) shouldBe Some(t)
    }
  }

  "parseDate" should "read the date in every spelling the pages use, inside any text" in {
    forSeeded(genDate)(d => dateSpellings(d).foreach { s =>
      withClue(s) {
        ScrapeDates.parseDate(s) shouldBe Some(d)
        ScrapeDates.parseDate(s"Data: $s (sala 1)") shouldBe Some(d)
      }
    })
  }

  it should "read no date where the calendar has none, and never throw" in {
    forSeeded(Gen.zip(Gen.choose(1, 99), Gen.choose(1, 99), Gen.choose(1000, 2999))) { (day, month, year) =>
      val valid = scala.util.Try(LocalDate.of(year, month, day)).isSuccess
      ScrapeDates.parseDate(f"$day%02d.$month%02d.$year") shouldBe (if valid then Some(LocalDate.of(year, month, day)) else None)
    }
  }

  "parseDateTime" should "pair a date and a clock in either order, with or without seconds" in {
    forSeeded(Gen.zip(genDate, genTime)) { (d, t) =>
      val expected = Some(d.atTime(t))
      val clock    = s"${pad(t.getHour)}:${pad(t.getMinute)}"
      dateSpellings(d).foreach { ds =>
        ScrapeDates.parseDateTime(s"$ds $clock") shouldBe expected
        ScrapeDates.parseDateTime(s"$ds, $clock:00") shouldBe expected
        ScrapeDates.parseDateTime(s"$clock $ds") shouldBe expected
      }
    }
  }

  it should "read back the venue-local time of an instant in every zone, across both DST changes and the repeated hour" in {
    // an instant every 30 minutes around the Europe (25 Oct 2026) and US (1 Nov 2026) fall-backs and the spring forwards
    val changes = Seq("2026-03-29T01:00:00Z", "2026-10-25T01:00:00Z", "2026-03-08T07:00:00Z", "2026-11-01T06:00:00Z").map(Instant.parse)
    val genInstant = for  change <- Gen.oneOf(changes); halfHours <- Gen.choose(-8, 8)  yield change.plusSeconds(halfHours * 1800L)
    val zones = Seq(TimeZones.Poland, TimeZones.UnitedKingdom, TimeZones.Germany, TimeZones.Spain, TimeZones.Canary, TimeZones.UsEastern, TimeZones.UsCentral)
    forSeeded(Gen.zip(genInstant, Gen.oneOf(zones))) { (instant, zone) =>
      val local = instant.atZone(zone).toLocalDateTime
      val page  = local.format(DateTimeFormatter.ofPattern("dd.MM.yyyy HH:mm"))
      ScrapeDates.parseDateTime(page) shouldBe Some(local)
    }
  }

  it should "read no screening from a date or clock cut short, and never throw" in {
    forSeeded(Gen.zip(genDate, genTime)) { (d, t) =>
      val full = s"${d.format(DateTimeFormatter.ofPattern("dd.MM.yyyy"))} ${pad(t.getHour)}:${pad(t.getMinute)}"
      // no proper prefix holds a whole date and a whole clock: a cut date has no year, a cut clock no minutes
      (0 until full.length).foreach(n => withClue(full.take(n))(ScrapeDates.parseDateTime(full.take(n)) shouldBe None))
    }
  }

  it should "never throw on junk made of date and clock pieces in the wrong places" in {
    val piece = Gen.oneOf("0", "31", "2026", "99", ".", "-", "/", ":", " ", "x", "ś", "60", "24", "\u0000")
    forSeeded(Gen.choose(0, 10).flatMap(Gen.listOfN(_, piece)).map(_.mkString)) { junk =>
      ScrapeDates.parseDateTime(junk).foreach(dt => ScrapeDates.parseDate(junk) shouldBe Some(dt.toLocalDate))
      ScrapeClock.meridiemClockIn(junk)
      ScrapeDates.parseDayMonth(junk)
    }
  }

  "the runtime readers" should "read the minutes a page printed, in each spelling" in {
    forSeeded(genMinutes) { total =>
      val (h, m) = (total / 60, total % 60)
      if h > 0 && m > 0 then {
        ScrapeRuntime.isoDurationMinutes(s"PT${h}H${m}M") shouldBe Some(total)
        ScrapeRuntime.hoursMinutesRuntime(s"$h godz. ${pad(m)} min.") shouldBe Some(total)
        ScrapeRuntime.hoursMinutesRuntime(s"${h}h ${m}m") shouldBe Some(total)
      }
      ScrapeRuntime.isoDurationMinutes(s"PT${total}M") shouldBe Some(total)
      ScrapeRuntime.hoursMinutesRuntime(s"ok. $total MIN") shouldBe Some(total)
      ScrapeRuntime.runtimeMinutesIn(s"0+ • $total min.") shouldBe Some(total)
      ScrapeRuntime.runtimeMinutesIn(s"Czas: ${total}min") shouldBe Some(total)
      ScrapeRuntime.firstNumberIn(s"Czas trwania: $total min") shouldBe Some(total)
      ScrapeRuntime.positiveMinutesOf(s"$h", s"$m") shouldBe Some(total)
    }
  }

  it should "hold a duration to the caller's inclusive bounds" in {
    // totals drawn on and either side of each bound, where an off-by-one lives
    val genCase = for  low <- Gen.choose(1, 300); span <- Gen.choose(0, 300); total <- Gen.oneOf(low - 1, low, low + 1, low + span - 1, low + span, low + span + 1, 150) 
      yield (math.max(total, 1), low, span)
    forSeeded(genCase) { (total, low, span) =>
      val high = low + span
      ScrapeRuntime.isoDurationMinutes(s"PT${total}M", low, high) shouldBe Option.when(total >= low && total <= high)(total)
    }
  }

  it should "read nothing from text with no duration, and never throw" in {
    val piece = Gen.oneOf("PT", "H", "M", "min", "godz", "h", "m", " ", "0", "7", "x", "-")
    forSeeded(Gen.choose(0, 8).flatMap(Gen.listOfN(_, piece)).map(_.mkString)) { junk =>
      ScrapeRuntime.isoDurationMinutes(junk).foreach(_ should be > 0)
      ScrapeRuntime.hoursMinutesRuntime(junk).foreach(_ should be > 0)
      ScrapeRuntime.runtimeMinutesIn(junk)
      ScrapeRuntime.firstNumberIn(junk)
    }
    ScrapeRuntime.positiveMinutesOf("0", "0") shouldBe None
  }

  // FOUND BY THE PROPERTY ABOVE (2026-12-27): a digit run past Int's range reaches `String.toInt` in `minutesOf`, so a venue's
  // runtime field holding a long number throws and takes the page's other screenings with it, where `runtimeMinutesIn` and
  // `firstNumberIn` answer None. Fixed: `minutesOf` reads with `toIntOption`.
  "a runtime digit run past Int's range" should "read as no runtime, not throw" in {
    ScrapeRuntime.hoursMinutesRuntime("99999999999 min") shouldBe None
    ScrapeRuntime.hoursMinutesRuntime("99999999 h") shouldBe None
    ScrapeRuntime.isoDurationMinutes("PT99999999999M") shouldBe None
    ScrapeRuntime.isoDurationMinutes("PT99999999H") shouldBe None
    ScrapeRuntime.positiveMinutesOf("99999999999", "1") shouldBe None
  }
}
