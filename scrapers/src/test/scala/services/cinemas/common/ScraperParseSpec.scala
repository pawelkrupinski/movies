package services.cinemas.common

import org.scalatest.matchers.should.Matchers
import services.titles.FormatTags
import org.scalatest.flatspec.AnyFlatSpec
import org.jsoup.Jsoup

import java.time.{LocalDate, LocalDateTime, LocalTime, MonthDay, Period}

/** Direct coverage for the parsing snippets shared across the cinema scrapers.
  * Each `*Client` spec exercises these via a real fixture, but the shared helper
  * earns its own edge-case tests (out-of-range time, the `&quot;` CSS quoting,
  * a custom `<dt>` selector) so a future tweak can't silently break one scraper. */
class ScraperParseSpec extends AnyFlatSpec with Matchers {

  "underDayHeaders" should "read each row under the last day header, and nothing before the first or under an unreadable one" in {
    val items = Seq("early", "day 3", "a", "b", "day ?", "lost", "day 5", "c")
    ScrapeDates.underDayHeaders(items) {
      case header if header.startsWith("day ") => header.drop(4).toIntOption.map(LocalDate.of(2026, 6, _))
    }((row, day) => Seq(s"$row@${day.getDayOfMonth}")) shouldBe Seq("a@3", "b@3", "c@5")
  }

  "atClock" should "put a date at the first HH:mm in the text" in {
    ScrapeClock.atClock(LocalDate.of(2026, 9, 6), "seans o 19:30 dziś") shouldBe Some(LocalDateTime.of(2026, 9, 6, 19, 30))
  }

  it should "be None for no clock and for one no clock has" in {
    ScrapeClock.atClock(LocalDate.of(2026, 9, 6), "brak godziny") shouldBe None
    ScrapeClock.atClock(LocalDate.of(2026, 9, 6), "25:99") shouldBe None
  }

  "isoDurationMinutes" should "read hours and minutes, either part alone, and a trailing seconds part" in {
    ScrapeRuntime.isoDurationMinutes("PT1H41M") shouldBe Some(101)
    ScrapeRuntime.isoDurationMinutes("PT2H") shouldBe Some(120)
    ScrapeRuntime.isoDurationMinutes("PT95M") shouldBe Some(95)
    ScrapeRuntime.isoDurationMinutes("PT1H30M0S") shouldBe Some(90)
  }

  it should "be None for an empty, zero or non-ISO duration" in {
    ScrapeRuntime.isoDurationMinutes("PT") shouldBe None
    ScrapeRuntime.isoDurationMinutes("PT0M") shouldBe None
    ScrapeRuntime.isoDurationMinutes("95 min") shouldBe None
  }

  it should "hold a runtime to the caller's inclusive bounds" in {
    ScrapeRuntime.isoDurationMinutes("PT29M", atLeast = 30, atMost = 300) shouldBe None
    ScrapeRuntime.isoDurationMinutes("PT30M", atLeast = 30, atMost = 300) shouldBe Some(30)
    ScrapeRuntime.isoDurationMinutes("PT5H", atLeast = 30, atMost = 300) shouldBe Some(300)
    ScrapeRuntime.isoDurationMinutes("PT5H1M", atLeast = 30, atMost = 300) shouldBe None
  }

  "isFeatureLength" should "admit 30 to 300 minutes, inclusive, and nothing outside" in {
    Seq(29, 30, 300, 301).map(ScrapeRuntime.isFeatureLength) shouldBe Seq(false, true, true, false)
  }

  "positiveMinutesOf" should "add the hour and minute groups, either absent, and refuse a zero total" in {
    ScrapeRuntime.positiveMinutesOf("1", "38") shouldBe Some(98)
    ScrapeRuntime.positiveMinutesOf(null, "95") shouldBe Some(95)
    ScrapeRuntime.positiveMinutesOf("2", null) shouldBe Some(120)
    ScrapeRuntime.positiveMinutesOf(null, null) shouldBe None
    ScrapeRuntime.positiveMinutesOf("0", "0") shouldBe None
  }

  "firstNumberIn" should "read the first run of digits, and none for one past Int's range" in {
    ScrapeRuntime.firstNumberIn("Czas trwania: 120 min") shouldBe Some(120)
    ScrapeRuntime.firstNumberIn("brak") shouldBe None
    ScrapeRuntime.firstNumberIn("99999999999 min") shouldBe None
  }

  "filmwebSlugYear" should "read a Filmweb film link's year, and nothing off another link" in {
    ScraperParse.filmwebSlugYear("https://www.filmweb.pl/film/Mistyczka-2026-10125135") shouldBe Some(2026)
    ScraperParse.filmwebSlugYear("https://www.filmweb.pl/film/Lalka-1174") shouldBe None
    ScraperParse.filmwebSlugYear("https://www.filmweb.pl/serial/Pucio-2026-10016294") shouldBe None
    ScraperParse.filmwebSlugYear("https://bilety.example.pl/Mistyczka-2026-10125135") shouldBe None
  }

  "filmwebSlugId" should "read a Filmweb film link's id, and nothing off another link" in {
    ScraperParse.filmwebSlugId("https://www.filmweb.pl/film/Mistyczka-2026-10125135/") shouldBe Some("10125135")
    ScraperParse.filmwebSlugId("https://www.filmweb.pl/serial/Pucio-2026-10016294") shouldBe None
    ScraperParse.filmwebSlugId("https://www.filmweb.pl/film/SomeTitle") shouldBe None
  }

  "yearTokenIn" should "read a 19xx/20xx year standing as a word, not one inside a longer number" in {
    ScraperParse.yearTokenIn("Polska, Kanada 2024, 95 min") shouldBe Some(2024)
    ScraperParse.yearTokenIn("premiera 2026-09-18") shouldBe Some(2026)
    ScraperParse.yearTokenIn("nr 120245, 1850") shouldBe None
  }

  "parseHHmm" should "pull the first HH:mm out of surrounding text" in {
    ScrapeClock.parseHHmm("seans o 19:30 dziś") shouldBe Some(LocalTime.of(19, 30))
  }

  it should "accept a single-digit hour" in {
    ScrapeClock.parseHHmm("9:05") shouldBe Some(LocalTime.of(9, 5))
  }

  it should "return None when there is no time" in {
    ScrapeClock.parseHHmm("brak godziny") shouldBe None
  }

  it should "return None for an out-of-range time instead of throwing" in {
    ScrapeClock.parseHHmm("25:99") shouldBe None
  }

  "clockAt" should "read an optional group that did not participate as no clock, not a throw" in {
    val m = raw"""${ScrapeClock.ClockParts}(?:-${ScrapeClock.ClockParts})?""".r.findFirstMatchIn("19:30").get
    ScrapeClock.clockAt(m, 1) shouldBe Some(LocalTime.of(19, 30))
    ScrapeClock.clockAt(m, 3) shouldBe None
  }

  "clock" should "read split-out numbers, and refuse a non-clock" in {
    ScrapeClock.clock("9", "05") shouldBe Some(LocalTime.of(9, 5))
    ScrapeClock.clock("24", "00") shouldBe None
    ScrapeClock.clock("19", "30-21") shouldBe None
  }

  "meridiemClockIn" should "read a 12-hour clock by its marker, and a 24-hour one whatever the marker" in {
    def read(text: String) = ScrapeClock.meridiemClockIn(text)
    read("Screen 2 · 3:30pm") shouldBe Some(LocalTime.of(15, 30))
    read("7.45 pm") shouldBe Some(LocalTime.of(19, 45))
    read("16:00") shouldBe Some(LocalTime.of(16, 0))
    read("no time") shouldBe None
    read("7:05 pm") shouldBe Some(LocalTime.of(19, 5))
    read("7:05 P.M.") shouldBe Some(LocalTime.of(19, 5))
    read("12:10 am") shouldBe Some(LocalTime.of(0, 10))
    read("12:10 pm") shouldBe Some(LocalTime.of(12, 10))
    read("10:10 am") shouldBe Some(LocalTime.of(10, 10))
    read("19:30") shouldBe Some(LocalTime.of(19, 30))
    read("19:30 pm") shouldBe Some(LocalTime.of(19, 30))
    read("0:15 am") shouldBe Some(LocalTime.of(0, 15))
    read("25:00 pm") shouldBe None
  }

  it should "not take a word after the clock that merely starts with a marker as one" in {
    def read(text: String) = ScrapeClock.meridiemClockIn(text)
    read("12:00 Amazing Grace") shouldBe Some(LocalTime.of(12, 0))
    read("12:00 Amélie") shouldBe Some(LocalTime.of(12, 0))
    read("7:00 AMC relay") shouldBe Some(LocalTime.of(7, 0))
    read("3:15 Pmplus") shouldBe Some(LocalTime.of(3, 15))
    read("3:30pm, Screen 2") shouldBe Some(LocalTime.of(15, 30))
    read("7.45 P.M.") shouldBe Some(LocalTime.of(19, 45))
  }

  "mentionsSubtitles" should "spot a subtitle note or category, not a word that merely contains one" in {
    ScraperParse.mentionsSubtitles("(Descriptive subtitles)") shouldBe true
    ScraperParse.mentionsSubtitles("Access - Cinema Subtitled") shouldBe true
    ScraperParse.mentionsSubtitles("Relaxed screening") shouldBe false
    ScraperParse.mentionsSubtitles("Nosubtitle") shouldBe false
  }

  "DayMonthYearPat" should "capture a month name that carries a diacritic" in {
    // `\w` is ASCII-only in Java, so it stops at the "ś"/"ź" and these two —
    // the only genitive month names with a diacritic — silently stop matching.
    Seq("4 września 2026" -> "września", "4 października 2026" -> "października",
        "4 grudnia 2026" -> "grudnia").foreach { case (text, month) =>
      ScrapeDates.DayMonthYearPat.findFirstMatchIn(text).map(_.group(2)) shouldBe Some(month)
    }
  }

  "DayMonthPat" should "capture a month name that carries a diacritic" in {
    Seq("4 września" -> "września", "4 października" -> "października",
        "7 czerwca" -> "czerwca").foreach { case (text, month) =>
      ScrapeDates.DayMonthPat.findFirstMatchIn(text).map(_.group(2)) shouldBe Some(month)
    }
  }

  // The numeric spellings below are the ones the clients parsed through their
  // own `DateTimeFormatter.ofPattern` copies: Kino Paradox / Apollo / Falenica
  // ("dd.MM.yyyy"), Nowe Horyzonty / Sfinks ("dd-MM-yyyy"), Cyfrowe Kino / Tatry
  // ("dd/MM/yyyy"), GCF / Kino Forum ("yyyy-MM-dd").
  "parseDate" should "read the day-first spellings the cinema pages use" in {
    Seq("06.09.2026", "6.09.2026", "06-09-2026", "06/09/2026").foreach { s =>
      withClue(s)(ScrapeDates.parseDate(s) shouldBe Some(LocalDate.of(2026, 9, 6)))
    }
  }

  it should "read an ISO date" in {
    ScrapeDates.parseDate("2026-09-06") shouldBe Some(LocalDate.of(2026, 9, 6))
  }

  it should "pull the first date out of surrounding text" in {
    ScrapeDates.parseDate("Data: 06.09.2026 18:00")       shouldBe Some(LocalDate.of(2026, 9, 6))
    ScrapeDates.parseDate("wtorek, 2026-09-08 (sala 1)")  shouldBe Some(LocalDate.of(2026, 9, 8))
    ScrapeDates.parseDate("/wydarzenie/2026-09-08-18-30") shouldBe Some(LocalDate.of(2026, 9, 8))
  }

  it should "return None for an impossible date, a bare time, or no date" in {
    Seq("31.02.2026", "12:30", "brak daty", "2026-13-01", "5.09").foreach { s =>
      withClue(s)(ScrapeDates.parseDate(s) shouldBe None)
    }
  }

  // Bilety24 / Kino Orzeł / Kino Aurum ("yyyy-MM-dd HH:mm"), DCF / Kino Mikro /
  // Kino Fenomen ("dd.MM.yyyy HH:mm"), Prom Kępa ("d.MM.yyyy, HH:mm"), SCK
  // Stargard ("yyyy-MM-dd HH:mm:ss").
  "parseDateTime" should "pair the date with the HH:mm beside it" in {
    val expected = LocalDateTime.of(2026, 9, 6, 18, 0)
    Seq("2026-09-06 18:00", "06.09.2026 18:00", "6.09.2026, 18:00", "2026-09-06 18:00:00",
        "Tytuł; Miejsce: Sala 1; Data: 06.09.2026 18:00", "18:00 06.09.2026").foreach { s =>
      withClue(s)(ScrapeDates.parseDateTime(s) shouldBe Some(expected))
    }
  }

  it should "return None when either half is missing" in {
    ScrapeDates.parseDateTime("2026-09-06")        shouldBe None
    ScrapeDates.parseDateTime("18:00")             shouldBe None
    ScrapeDates.parseDateTime("2026-09-06-18-30")  shouldBe None  // `-HH-mm` is not an HH:mm
  }

  "polishMonth" should "resolve genitive, nominative and abbreviated spellings in any case" in {
    Seq("września" -> 9, "Września" -> 9, "WRZEŚNIA" -> 9, "wrzesień" -> 9, "wrz" -> 9, "Wrz" -> 9,
        "października" -> 10, "paź" -> 10, "maja" -> 5, "maj" -> 5, "Czerwiec" -> 6, "cze " -> 6).foreach {
      case (token, month) => withClue(token)(ScrapeDates.polishMonth(token) shouldBe Some(month))
    }
    ScrapeDates.polishMonth("sala") shouldBe None
  }

  // Kino Amok / CSW Toruń / Pod Baranami ("5 września"), Iluzjon ("5 Czerwca -
  // Piątek"), Kinomuzeum / Ekobilet ("10 cze"), Kino Bułgarska.
  "parseDayMonth" should "read a day followed by a Polish month name in any spelling" in {
    Seq("5 września" -> MonthDay.of(9, 5), "Piątek, 5 września" -> MonthDay.of(9, 5),
        "5 Czerwca - Piątek" -> MonthDay.of(6, 5), "10 cze" -> MonthDay.of(6, 10),
        "1 Styczeń" -> MonthDay.of(1, 1), "31 października, 18:00" -> MonthDay.of(10, 31)).foreach {
      case (text, expected) => withClue(text)(ScrapeDates.parseDayMonth(text) shouldBe Some(expected))
    }
  }

  it should "return None for an impossible day or a word that is not a month" in {
    Seq("31 kwietnia", "5 sala", "godz. 18:00", "").foreach { s =>
      withClue(s)(ScrapeDates.parseDayMonth(s) shouldBe None)
    }
  }

  // Kino Zorza / Kino Roma spell the day header "5.09" with no year.
  "parseNumericDayMonth" should "read a dotted day.month" in {
    ScrapeDates.parseNumericDayMonth("Piątek 5.09") shouldBe Some(MonthDay.of(9, 5))
    ScrapeDates.parseNumericDayMonth("31.12")       shouldBe Some(MonthDay.of(12, 31))
    ScrapeDates.parseNumericDayMonth("12.30")       shouldBe None
    ScrapeDates.parseNumericDayMonth("sala 3")      shouldBe None
  }

  // Kino Agrafka / OKF Iluzja / Sokół Brzozów / System Biletowy / Kino Zbyszek
  // ("4 września 2026", "Piątek, 12 Października 2026").
  "parseDayMonthYear" should "read the explicit year" in {
    ScrapeDates.parseDayMonthYear("4 września 2026")             shouldBe Some(LocalDate.of(2026, 9, 4))
    ScrapeDates.parseDayMonthYear("Piątek, 12 Października 2026") shouldBe Some(LocalDate.of(2026, 10, 12))
    ScrapeDates.parseDayMonthYear("9 czerwca 2026, 17:00")       shouldBe Some(LocalDate.of(2026, 6, 9))
  }

  it should "return None without a year, or for an impossible date" in {
    ScrapeDates.parseDayMonthYear("4 września")      shouldBe None
    ScrapeDates.parseDayMonthYear("31 lutego 2026")  shouldBe None
  }

  "upcomingDate" should "keep a recent date this year and roll an older one into next year" in {
    val today = LocalDate.of(2026, 9, 6)
    ScrapeDates.upcomingDate(MonthDay.of(9, 5), today)  shouldBe Some(LocalDate.of(2026, 9, 5))
    ScrapeDates.upcomingDate(MonthDay.of(12, 24), today) shouldBe Some(LocalDate.of(2026, 12, 24))
    ScrapeDates.upcomingDate(MonthDay.of(7, 20), today)  shouldBe Some(LocalDate.of(2026, 7, 20))  // 48 days back
    ScrapeDates.upcomingDate(MonthDay.of(7, 1), today)   shouldBe Some(LocalDate.of(2027, 7, 1))   // 67 days back
    ScrapeDates.upcomingDate(MonthDay.of(1, 13), today)  shouldBe Some(LocalDate.of(2027, 1, 13))
  }

  it should "honour a caller's own grace window" in {
    val today = LocalDate.of(2026, 9, 6)
    ScrapeDates.upcomingDate(MonthDay.of(7, 1), today, grace = Period.ofMonths(6)) shouldBe Some(LocalDate.of(2026, 7, 1))
    ScrapeDates.upcomingDate(MonthDay.of(8, 25), today, grace = Period.ofWeeks(1)) shouldBe Some(LocalDate.of(2027, 8, 25))
  }

  // A January page still listing last week's December rows: those are last December's — read as this
  // year's they were showtimes 11 months ahead, which no past-row filter drops.
  it should "date a leftover December row read in early January to the December just gone" in {
    val today = LocalDate.of(2027, 1, 2)
    ScrapeDates.upcomingDate(MonthDay.of(12, 30), today) shouldBe Some(LocalDate.of(2026, 12, 30))
    ScrapeDates.upcomingDate(MonthDay.of(1, 20), today)  shouldBe Some(LocalDate.of(2027, 1, 20))
    ScrapeDates.upcomingDate(MonthDay.of(10, 1), today)  shouldBe Some(LocalDate.of(2027, 10, 1))
    ScrapeDates.upcomingMonthDate(MonthDay.of(12, 30), today) shouldBe Some(LocalDate.of(2027, 12, 30))
  }

  // A long grace (KinoBulgarska's six months) must not cap the horizon: in February an October date
  // is the October ahead, not last October's — only a row from the last month is read as the past.
  it should "keep a date months ahead in the year ahead under a long grace" in {
    val today = LocalDate.of(2027, 2, 10)
    ScrapeDates.upcomingDate(MonthDay.of(10, 1), today, grace = Period.ofMonths(6)) shouldBe Some(LocalDate.of(2027, 10, 1))
    ScrapeDates.upcomingDate(MonthDay.of(12, 20), today, grace = Period.ofMonths(6)) shouldBe Some(LocalDate.of(2027, 12, 20))
    ScrapeDates.upcomingDate(MonthDay.of(1, 25), today, grace = Period.ofMonths(6)) shouldBe Some(LocalDate.of(2027, 1, 25))
  }

  "upcomingMonthDate" should "keep the current month this year and roll any earlier month forward" in {
    val today = LocalDate.of(2026, 9, 20)
    ScrapeDates.upcomingMonthDate(MonthDay.of(9, 1), today)  shouldBe Some(LocalDate.of(2026, 9, 1))
    ScrapeDates.upcomingMonthDate(MonthDay.of(9, 25), today) shouldBe Some(LocalDate.of(2026, 9, 25))
    ScrapeDates.upcomingMonthDate(MonthDay.of(8, 31), today) shouldBe Some(LocalDate.of(2027, 8, 31))
    ScrapeDates.upcomingMonthDate(MonthDay.of(1, 5), today)  shouldBe Some(LocalDate.of(2027, 1, 5))
  }

  it should "return None for 29 February in a non-leap year rather than clamp it" in {
    ScrapeDates.upcomingDate(MonthDay.of(2, 29), LocalDate.of(2026, 1, 10)) shouldBe None
  }

  // December 2027 listing "29 lutego": 2027 has no 29 February, but the date it means is next
  // year's leap day, not a non-date — dropping it would lose a real screening two months out.
  it should "place 29 February in next year's leap year when this year has none" in {
    ScrapeDates.upcomingDate(MonthDay.of(2, 29), LocalDate.of(2027, 12, 20)) shouldBe Some(LocalDate.of(2028, 2, 29))
    ScrapeDates.upcomingMonthDate(MonthDay.of(2, 29), LocalDate.of(2027, 12, 20)) shouldBe Some(LocalDate.of(2028, 2, 29))
    ScrapeDates.upcomingDate(MonthDay.of(2, 29), LocalDate.of(2027, 3, 1)) shouldBe None
  }

  "cssUrl" should "unwrap a plain url()" in {
    ScrapeImages.cssUrl("background-image: url(/img/a.jpg)") shouldBe Some("/img/a.jpg")
  }

  it should "unwrap single, double and &quot; quoting" in {
    ScrapeImages.cssUrl("""url('a.jpg')""")            shouldBe Some("a.jpg")
    ScrapeImages.cssUrl("""url("b.jpg")""")            shouldBe Some("b.jpg")
    ScrapeImages.cssUrl("""url(&quot;c.jpg&quot;)""")  shouldBe Some("c.jpg")
  }

  it should "return None when there is no url()" in {
    ScrapeImages.cssUrl("color: red") shouldBe None
  }

  "largestImageSource" should "take the srcset's widest candidate over src, and src without one" in {
    def img(html: String) = Jsoup.parse(html, "https://kino.example/repertuar/").selectFirst("img")
    // Kino Metalowiec's markup: `src` is the 728x1024 copy, the srcset lists the 1821w original last.
    val wordpress = img("""<img src="/up/m-728x1024.jpg" srcset="/up/m-728x1024.jpg 728w, /up/m-213x300.jpg 213w, /up/m.jpg 1821w">""")
    ScrapeImages.largestImageSource(wordpress) shouldBe Some("/up/m.jpg")
    ScrapeImages.largestImageUrl(wordpress)    shouldBe Some("https://kino.example/up/m.jpg")
    ScrapeImages.largestImageSource(img("""<img src="a.jpg" srcset="a.jpg, a@2x.jpg 2x">""")) shouldBe Some("a@2x.jpg")
    // A comma inside a URL (an image CDN's transform) does not split it.
    ScrapeImages.largestImageSource(img("""<img srcset="https://cdn.example/w_300,h_450/p.jpg 300w,https://cdn.example/w_600,h_900/p.jpg 600w">""")) shouldBe
      Some("https://cdn.example/w_600,h_900/p.jpg")
    ScrapeImages.largestImageSource(img("""<img src=" p.jpg " srcset="">""")) shouldBe Some("p.jpg")
    ScrapeImages.largestImageSource(img("""<img src="">""")) shouldBe None
    // Avada's lazy-load placeholder srcset (Kino Remus, SCK Stargard) is no image: the src stays.
    ScrapeImages.largestImageSource(img("""<img src="/up/jumbo.jpg" srcset="data:image/svg+xml,%3Csvg%20width%3D%27835%27%3E%3C%2Fsvg%3E 835w">""")) shouldBe
      Some("/up/jumbo.jpg")
  }

  "runtimeMinutesIn" should "read the first count of minutes, spaced or not, and nothing without one" in {
    ScrapeRuntime.runtimeMinutesIn("0+ • 119 min.")        shouldBe Some(119)
    ScrapeRuntime.runtimeMinutesIn("Czas: 45min")          shouldBe Some(45)
    ScrapeRuntime.runtimeMinutesIn("90 minut, 2D")         shouldBe Some(90)
    ScrapeRuntime.runtimeMinutesIn("120 min / 2 x 60 min") shouldBe Some(120)
    ScrapeRuntime.runtimeMinutesIn("komedia, 2026")        shouldBe None
    ScrapeRuntime.runtimeMinutesIn("95 MIN")               shouldBe None // case-sensitive, as the clients it replaced
  }

  "hoursMinutesRuntime" should "read the Polish spellings and the short 1h 50m one" in {
    ScrapeRuntime.hoursMinutesRuntime("1 godz. 37 min.") shouldBe Some(97)
    ScrapeRuntime.hoursMinutesRuntime("95 min") shouldBe Some(95)
    ScrapeRuntime.hoursMinutesRuntime("1h 50m") shouldBe Some(110)
    ScrapeRuntime.hoursMinutesRuntime("2h 42m") shouldBe Some(162)
    ScrapeRuntime.hoursMinutesRuntime("Marzec") shouldBe None
  }

  "strongLabeledFields" should "map each <strong>label:</strong> to the text right after it, first value winning" in {
    val html = Jsoup.parse("<div><p><strong>reżyseria: </strong>Georgia Oakley<br/><strong>Produkcja:</strong> USA<br/>" +
      "<strong>reżyseria:</strong> Someone Else<br/><strong>pusta:</strong><em>x</em></p></div>").selectFirst("div")
    ScraperParse.strongLabeledFields(html) shouldBe Map("reżyseria" -> "Georgia Oakley", "produkcja" -> "USA")
  }

  "kinoZaRogiemTerms" should "read the network catalogue's director, country and year terms, under either director slug" in {
    val credits = Jsoup.parse("""<b>Koszmarek reż. <a href="https://kinozarogiem.pl/re_yseria/steve-hudson/">Steve Hudson</a>,
      <a href="https://kinozarogiem.pl/re_zyseria/toby-genkel/">Toby Genkel</a>,
      <a href="https://kinozarogiem.pl/produkcja/koprodukcja/">Koprodukcja</a>,
      <a href="https://kinozarogiem.pl/produkcja/czechy/">Czechy</a>,
      <a href="https://kinozarogiem.pl/rok_produkcji_filmu/2024/">2024</a></b>""").body
    val terms = ScraperParse.kinoZaRogiemTerms(credits)
    terms.director shouldBe Seq("Steve Hudson", "Toby Genkel")
    terms.countries shouldBe Seq("Czechy")
    terms.releaseYear shouldBe Some(2024)
  }

  "ddField" should "return the <dd> after the matching <dt> (case-insensitive label)" in {
    val document = Jsoup.parse(
      "<dl><dt>Rok produkcji</dt><dd>2024</dd><dt>Reżyseria</dt><dd>Jan Kowalski</dd></dl>"
    )
    ScraperParse.ddField(document, "rok produkcji") shouldBe Some("2024")
    ScraperParse.ddField(document, "reżyseria")     shouldBe Some("Jan Kowalski")
  }

  it should "honour a custom dt selector and ignore dt outside it" in {
    val document = Jsoup.parse(
      "<dl class='x'><dt>Czas</dt><dd>90 min</dd></dl><dl><dt>Czas</dt><dd>WRONG</dd></dl>"
    )
    ScraperParse.ddField(document, "czas", "dl.x dt") shouldBe Some("90 min")
  }

  it should "return None for a missing label or an empty dd" in {
    val document = Jsoup.parse("<dl><dt>Rok</dt><dd>   </dd></dl>")
    ScraperParse.ddField(document, "rok")     shouldBe None // empty dd → None
    ScraperParse.ddField(document, "gatunek") shouldBe None // no such dt
  }

  "ddItems" should "split the <dd> after the label into its comma-separated items" in {
    val document = Jsoup.parse("<dl><dt>Obsada</dt><dd> Jan Kowalski,  Anna Nowak , </dd><dt>Rok</dt><dd></dd></dl>")
    ScraperParse.ddItems(document, "obsada") shouldBe Seq("Jan Kowalski", "Anna Nowak")
    ScraperParse.ddItems(document, "rok")    shouldBe empty
  }

  "onSite" should "keep an absolute URL and put a path, with or without its slash, under the site" in {
    val onSite = ScraperParse.onSite("https://kino.pl")
    onSite("https://cdn.kino.pl/a.jpg") shouldBe "https://cdn.kino.pl/a.jpg"
    onSite("/film/x")                   shouldBe "https://kino.pl/film/x"
    onSite("film/x")                    shouldBe "https://kino.pl/film/x"
  }

  "minutesOf" should "add the hours and minutes a pattern captured, an unmatched group as none" in {
    ScrapeRuntime.minutesOf("1", "30") shouldBe 90
    ScrapeRuntime.minutesOf(null, "95") shouldBe 95
    ScrapeRuntime.minutesOf("2", null)  shouldBe 120
  }

  "extractFormatTags" should "split a parenthesised format tag into clean title + display tokens" in {
    FormatTags.extractFormatTags("Film (2D NAPISY)")  shouldBe (("Film", List("2D", "NAP")))
    FormatTags.extractFormatTags("Film (2D DUBBING)") shouldBe (("Film", List("2D", "DUB")))
    FormatTags.extractFormatTags("Film (3D)")         shouldBe (("Film", List("3D")))
  }

  it should "handle a separator-suffix tag (` / 2D dubbing`, ` - napisy`)" in {
    FormatTags.extractFormatTags("Straszny film / 2D dubbing") shouldBe (("Straszny film", List("2D", "DUB")))
    FormatTags.extractFormatTags("Straszny film - napisy")     shouldBe (("Straszny film", List("NAP")))
    FormatTags.extractFormatTags("Film lektor")                shouldBe (("Film", List("LEK")))
  }

  // Nove Kino (Atlantic/Wisła) separates the format with an EN-DASH, not a hyphen
  // ("Wielkie piękno – napisy"); the bespoke ` - `-only splitter it used to have
  // missed that and left the suffix in the title (lost the badge, risked the
  // dub/napisy slot flip-flop). A real dash-bearing title still survives.
  it should "strip a format suffix after an en-dash, leaving a real dash-bearing title intact" in {
    FormatTags.extractFormatTags("Wielkie piękno – napisy") shouldBe (("Wielkie piękno", List("NAP")))
    FormatTags.extractFormatTags("Mission - Impossible")    shouldBe (("Mission - Impossible", Nil))
  }

  // Planet Cinema Oświęcim glues the separator to the LAST title word, then
  // space-separates the format: "Straszny Film- 2D dubbing". Dropping the format
  // words must not leave a dangling "Film-", or the dubbed/subtitled variants
  // fragment into their own row instead of merging with the canonical title.
  it should "trim a separator glued to the last title word (`Film- 2D dubbing`)" in {
    FormatTags.extractFormatTags("Straszny Film- 2D dubbing")      shouldBe (("Straszny Film", List("2D", "DUB")))
    FormatTags.extractFormatTags("Władcy Wszechświata- 2D napisy") shouldBe (("Władcy Wszechświata", List("2D", "NAP")))
  }

  // Forum Bolesławiec (bilety24) glues the version word to the title with an
  // underscore — "Supergirl_dubbing", "Spider-Man. Całkiem nowy dzień_3D" — so
  // the dubbed/subtitled/3D variants must un-glue, merge to one title, and yield
  // the format token; a non-version underscore must be left intact.
  it should "un-glue an underscore-glued format word into clean title + token" in {
    FormatTags.extractFormatTags("Supergirl_dubbing") shouldBe (("Supergirl", List("DUB")))
    FormatTags.extractFormatTags("Supergirl_napisy")  shouldBe (("Supergirl", List("NAP")))
    FormatTags.extractFormatTags("Spider-Man. Całkiem nowy dzień_3D") shouldBe
      (("Spider-Man. Całkiem nowy dzień", List("3D")))
  }

  // Ekobilet and MSI venues qualify the version with the language it is in —
  // "Lalka | 2D | PL" (Wielicka Mediateka), "Lalka 2D PL" (Kino Radość),
  // "… | DUBBING PL" (Kino Starówka). The bare "PL" is only a qualifier when a
  // format word sits right before it; a title that merely ends in "PL" is kept.
  it should "drop a trailing PL language qualifier that follows a format word" in {
    FormatTags.extractFormatTags("Lalka | 2D | PL")   shouldBe (("Lalka", List("2D")))
    FormatTags.extractFormatTags("Lalka 2D PL")       shouldBe (("Lalka", List("2D")))
    FormatTags.extractFormatTags("Asterix | DUBBING PL") shouldBe (("Asterix", List("DUB")))
    FormatTags.extractFormatTags("Obcy - napisy PL")  shouldBe (("Obcy", List("NAP")))
    FormatTags.extractFormatTags("Kino PL")           shouldBe (("Kino PL", Nil))
    FormatTags.extractFormatTags("Made in PL")        shouldBe (("Made in PL", Nil))
  }

  it should "leave a non-version underscore (date, programme tag) intact" in {
    FormatTags.extractFormatTags("Seans w ciemno_7.26") shouldBe (("Seans w ciemno_7.26", Nil))
    FormatTags.extractFormatTags("Monterey Pop_DKF")    shouldBe (("Monterey Pop_DKF", Nil))
  }

  // Kino Oskard (bilety24) glues the version word with a SLASH and no spaces —
  // "Supergirl/dubbing", "…dzień/napisy" — so the variants must un-glue + merge
  // like the underscore case; a real slashed title ("AC/DC", "Face/Off") whose
  // word after the slash isn't a version word must be left whole.
  it should "un-glue a slash-glued version word but keep a real slashed title" in {
    FormatTags.extractFormatTags("Supergirl/dubbing")             shouldBe (("Supergirl", List("DUB")))
    FormatTags.extractFormatTags("Spider-Man. Nowy dzień/napisy") shouldBe (("Spider-Man. Nowy dzień", List("NAP")))
    FormatTags.extractFormatTags("AC/DC")                         shouldBe (("AC/DC", Nil))
    FormatTags.extractFormatTags("Face/Off")                      shouldBe (("Face/Off", Nil))
  }

  // Screening-type labels (premiere / special / pre-premiere / a cinema's own
  // code) are NOT format — they keep the screening its own card, so
  // extractFormatTags leaves them (and any format word sitting behind them) in
  // place rather than stripping/partial-stripping.
  it should "keep a screening-type label in the title (not treated as a format tag)" in {
    FormatTags.extractFormatTags("Spider-Man - Pokaz specjalny")     shouldBe (("Spider-Man - Pokaz specjalny", Nil))
    FormatTags.extractFormatTags("Zaproszenie - przedpremiera")      shouldBe (("Zaproszenie - przedpremiera", Nil))
    FormatTags.extractFormatTags("Ojczyzna - pokaz przedpremierowy") shouldBe (("Ojczyzna - pokaz przedpremierowy", Nil))
    FormatTags.extractFormatTags("Backrooms - UROCZYSTA POLSKA PREMIERA") shouldBe (("Backrooms - UROCZYSTA POLSKA PREMIERA", Nil))
  }

  // Ukrainian-screening guard: a dub/lektor word directly after "ukraiński"/
  // "ukrainian" is NOT a format tag — that screening is a distinct audience and
  // keeps its whole title (stays its own card). Must hold in bare, paren AND
  // bracket shapes (the paren form otherwise collapses onto the base). Only
  // dub/lektor are guarded — napisy/2D still strip.
  it should "keep a Ukrainian dub/lektor screening whole in every shape (guard)" in {
    FormatTags.extractFormatTags("Toy Story 5 ukraiński dubbing")   shouldBe (("Toy Story 5 ukraiński dubbing", Nil))
    FormatTags.extractFormatTags("Toy Story 5 (ukraiński dubbing)") shouldBe (("Toy Story 5 (ukraiński dubbing)", Nil))
    FormatTags.extractFormatTags("Toy Story 5 [ukraiński dubbing]") shouldBe (("Toy Story 5 [ukraiński dubbing]", Nil))
    FormatTags.extractFormatTags("Straszny film ukrainian lektor")  shouldBe (("Straszny film ukrainian lektor", Nil))
    // a NON-guarded format word (napisy) still strips even next to "ukraiński"
    FormatTags.extractFormatTags("Toy Story 5 ukraiński napisy")    shouldBe (("Toy Story 5 ukraiński", List("NAP")))
  }

  // "dolby" is the bare carrier word and yields no token; "atmos" carries the
  // ATMOS badge, so "Dolby Atmos", a bare trailing "Atmos", and a standalone
  // "(Atmos)" paren all surface exactly one ATMOS token (deduplicated).
  it should "emit an ATMOS token for atmos but not for the bare 'dolby' carrier" in {
    FormatTags.extractFormatTags("Dzień objawienia (2D NAPISY DOLBY ATMOS)") shouldBe
      (("Dzień objawienia", List("2D", "NAP", "ATMOS")))
    FormatTags.extractFormatTags("Spider-Man - 2D NAP ATMOS") shouldBe
      (("Spider-Man", List("2D", "NAP", "ATMOS")))
    FormatTags.extractFormatTags("Vaiana (Dolby Atmos)") shouldBe (("Vaiana", List("ATMOS")))
    FormatTags.extractFormatTags("Vaiana (Atmos)")       shouldBe (("Vaiana", List("ATMOS")))
  }

  it should "return (title, Nil) for a title with no format tag" in {
    FormatTags.extractFormatTags("Mavka. Prawdziwy mit") shouldBe (("Mavka. Prawdziwy mit", Nil))
  }

  it should "not mangle a real dash/colon title" in {
    FormatTags.extractFormatTags("Tom i Jerry: Przygoda w muzeum") shouldBe
      (("Tom i Jerry: Przygoda w muzeum", Nil))
  }

  it should "agree byte-for-byte with stripFormatTags on the cleaned title" in {
    val inputs = Seq(
      "Film (2D NAPISY)", "Straszny film / 2D dubbing", "Straszny film - napisy",
      "Dzień objawienia (2D NAPISY DOLBY ATMOS)", "Mavka. Prawdziwy mit",
      "Tom i Jerry: Przygoda w muzeum", "Toy story 5 (2D DUBBING DOLBY ATMOS)",
      "Film [2D napisy]", "DKF - Some film"
    )
    inputs.foreach(in => FormatTags.extractFormatTags(in)._1 shouldBe FormatTags.stripFormatTags(in))
  }

  "canonicalTrailer" should "canonicalise YouTube embed / watch / youtu.be to the watch form" in {
    ScraperParse.canonicalTrailer("https://www.youtube.com/embed/AYq1ljpbNfA?feature=oembed") shouldBe
      Some("https://www.youtube.com/watch?v=AYq1ljpbNfA")
    ScraperParse.canonicalTrailer("https://www.youtube.com/watch?v=C-h48bml6k0") shouldBe
      Some("https://www.youtube.com/watch?v=C-h48bml6k0")
    ScraperParse.canonicalTrailer("https://youtu.be/H1jQ_5vNGYk") shouldBe
      Some("https://www.youtube.com/watch?v=H1jQ_5vNGYk")
  }

  it should "pass a Vimeo URL through unchanged and drop anything else" in {
    ScraperParse.canonicalTrailer("https://player.vimeo.com/video/12345") shouldBe
      Some("https://player.vimeo.com/video/12345")
    ScraperParse.canonicalTrailer("https://example.com/not-a-trailer") shouldBe None
  }

  "stripUrls" should "remove http(s) and bare www tokens and tidy the whitespace they leave" in {
    SynopsisProse.stripUrls("Świetny film. Więcej: www.example.pl")  shouldBe "Świetny film. Więcej:"
    SynopsisProse.stripUrls("Zobacz https://foo.bar/x teraz")        shouldBe "Zobacz teraz"
    SynopsisProse.stripUrls("Instagram: https://instagram.com/abc")  shouldBe "Instagram:"
    SynopsisProse.stripUrls("Opis bez żadnych linków.")              shouldBe "Opis bez żadnych linków."
  }

  "cleanSynopsis" should "drop the named junk sub-trees and strip residual plain-text URLs" in {
    val html =
      """<div class="tresc">
        |  <div class="trailer"><a href="x">https://youtube.com/watch?v=abc</a></div>
        |  <p>Prawdziwy opis filmu o miłości i stracie.</p>
        |  <div class="terminy"><h2>Dostępne terminy</h2><a>Kup bilet</a></div>
        |  <p>Więcej: www.kino.pl</p>
        |</div>""".stripMargin
    val out = SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.tresc"), "div.terminy", "div.trailer")
    out should include ("Prawdziwy opis filmu o miłości i stracie")
    out should not include "Dostępne terminy"
    out should not include "Kup bilet"
    out should not include "youtube.com"
    out should not include "www.kino.pl"
  }

  it should "operate on a clone, leaving the live DOM intact for other fields" in {
    val el = Jsoup.parse("""<div class="c"><span class="junk">x</span>opis</div>""").selectFirst("div.c")
    SynopsisProse.cleanSynopsis(el, "span.junk")
    Option(el.selectFirst("span.junk")) should not be empty // original untouched
  }

  it should "preserve paragraph breaks between sibling <p> blocks" in {
    val html = """<div class="t"><p>Pierwszy akapit opisu filmu.</p><p>Drugi akapit, osobny.</p></div>"""
    SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.t")) shouldBe
      "Pierwszy akapit opisu filmu.\n\nDrugi akapit, osobny."
  }

  it should "drop a URL-only paragraph without leaving a blank-line gap" in {
    val html = """<div class="t"><p>Prawdziwy opis.</p><p>https://youtu.be/x</p><p>Ostatni akapit.</p></div>"""
    SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.t")) shouldBe
      "Prawdziwy opis.\n\nOstatni akapit."
  }

  it should "render <br> as a single line break and <p> as a blank line" in {
    val html = """<div class="t"><p>Linia jeden<br>Linia dwa</p><p>Akapit dwa.</p></div>"""
    SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.t")) shouldBe
      "Linia jeden\nLinia dwa\n\nAkapit dwa."
  }

  "blockText" should "fall back to flat text when the element has no block children" in {
    SynopsisProse.blockText(Jsoup.parse("<span>Jeden akapit bez struktury.</span>").selectFirst("span")).trim shouldBe
      "Jeden akapit bez struktury."
  }

  it should "preserve <b>/<strong> as **bold** and <i>/<em> as *italic*" in {
    val html = """<div class="t"><p>Zwykły <b>pogrubiony</b> i <em>kursywa</em> tekst.</p></div>"""
    SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.t")) shouldBe
      "Zwykły **pogrubiony** i *kursywa* tekst."
  }

  it should "skip empty emphasis tags so they can't emit a bare ****" in {
    val html = """<div class="t"><p>Opis<b></b> filmu.</p></div>"""
    SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.t")) shouldBe "Opis filmu."
  }

  it should "move whitespace inside an emphasis tag outside the markers (so CommonMark renders it)" in {
    // `<b>pogrubiony </b>` would otherwise emit `**pogrubiony **`, which iOS
    // (strict CommonMark) renders literally — the space must hop outside.
    val html = """<div class="t"><p>A <b>pogrubiony </b>tekst.</p></div>"""
    SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.t")) shouldBe "A **pogrubiony** tekst."
  }

  it should "drop an emphasis tag whose content is only whitespace" in {
    val html = """<div class="t"><p>A <b> </b>B.</p></div>"""
    SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.t")) shouldBe "A B."
  }

  it should "skip block-spanning emphasis (can't bold across a paragraph) and keep the prose" in {
    val html = """<div class="t"><b><p>Pierwszy akapit.</p><p>Drugi akapit.</p></b></div>"""
    SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.t")) shouldBe
      "Pierwszy akapit.\n\nDrugi akapit."
  }

  it should "skip nested emphasis (only the leaf wins, no broken ***…* **)" in {
    val html = """<div class="t"><p>W filmie <b><i>Tytuł</i></b> coś.</p></div>"""
    // The <b> contains an <i>, so bold is skipped; the leaf <i> still emphasises.
    SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.t")) shouldBe "W filmie *Tytuł* coś."
  }

  it should "not throw when an emphasis tag wraps only a Unicode space (em-space survives .text.trim)" in {
    // U+2003 passes the insertion filter (trim keeps chars > 0x20) but counts as
    // whitespace to the tidy pass — the all-whitespace pair must collapse, not
    // index past the segment end.
    val html = "<div class=\"t\"><p>A <b>\u2003</b>B.</p></div>"
    val out = SynopsisProse.cleanSynopsis(Jsoup.parse(html).selectFirst("div.t"))
    out should not include "**"
    out should startWith ("A")
    out should endWith ("B.")
  }

  // og:image values the recorded fixture corpus actually carries: site-wide defaults (a venue's
  // logo, its share card, the ticketing platform's svg) that sit on EVERY film page, and real
  // per-film posters — one under bilety24's `dealer-default/` path, which is not a default image.
  private def withOgImage(url: String) = Jsoup.parse(s"""<head><meta property="og:image" content="$url"></head>""")

  "ogImage" should "reject a site-wide logo / opengraph / share-card / placeholder default" in {
    Seq(
      "https://kinoteka.pl/wp-content/uploads/2024/04/kinoteka-opengraph.png",
      "https://bok.waw.pl/upload/thumb/2022/01/logo-bok_auto_640x640.jpg",
      "https://www.charlie.pl/pliki/Kino_CHARLIE_logo_kina.jpg",
      "https://image.bilety24.pl/original/dealer-default/892/kino-orzel-logo2.jpg",
      "https://ck-lublin.bilety24.pl/wp-content/uploads/2023/12/PAN-BILET_warsztaty_svg.svg",
      "https://www.iluzjon.fn.org.pl/public/images/no-photo.jpg",
      "https://kinomuranow.pl/sites/default/files/share/kino_share.png",
      "https://bilety.pckul.pl/images/pck2/favicon.png",
      "/images/og-image.jpg",
      // bilety24's stand-ins for an event its venue gave no image
      "https://image.bilety24.pl/not-found",
      "https://image.bilety24.pl/original/dealer-default/1410/.png"
    ).foreach(url => withClue(url)(ScrapeImages.ogImage(withOgImage(url)) shouldBe None))
  }

  it should "keep a real per-film poster, under a `dealer-default/` path or with a 'logotypow' word" in {
    Seq(
      "https://image.bilety24.pl/sf_api_thumb_400/dealer-default/1366/ojczyzna-plakat.jpg",
      "https://image.bilety24.pl/sf_api_thumb_400/dealer-default/1366/niesamowite-przygody-skarpetek-3-ale-kosmos-plakat-bez-logotypow.png",
      "https://kinopalacowe.pl//media/gallery/md/Milczaca_przyjacioka_plakat_PL_LQ_QdioOiK.jpg"
    ).foreach(url => withClue(url)(ScrapeImages.ogImage(withOgImage(url)) shouldBe Some(url)))
  }

  it should "reject the site-wide Kinoteka og:image on a recorded film page" in {
    val html = clients.tools.FixtureFile.read("test/resources/fixtures/kinoteka/kinoteka.pl/film/audiencja-kinoteka-kultury-i-sztuki")
    ScrapeImages.ogImage(Jsoup.parse(html)) shouldBe None
  }

  it should "return None when the page has no og:image" in {
    ScrapeImages.ogImage(Jsoup.parse("<head></head>")) shouldBe None
  }

  private def firstImg(html: String) =
    Jsoup.parse(html, "https://book.ilkleycinema.co.uk/IlkleyCinema.dll/").selectFirst("img")

  "imageUrl" should "resolve a relative image against the page" in {
    ScrapeImages.imageUrl(firstImg("""<img src="/ICI/1.jpeg">""")) shouldBe Some("https://book.ilkleycinema.co.uk/ICI/1.jpeg")
    ScrapeImages.imageUrl(firstImg("""<img data-src="a.png">"""), "data-src") shouldBe
      Some("https://book.ilkleycinema.co.uk/IlkleyCinema.dll/a.png")
  }

  it should "read a blank or missing image as no image, not as the page's own URL" in {
    ScrapeImages.imageUrl(firstImg("""<img src="" alt="Sense and Sensibility">""")) shouldBe None
    ScrapeImages.imageUrl(firstImg("""<img src="  ">""")) shouldBe None
    ScrapeImages.imageUrl(firstImg("""<img alt="x">""")) shouldBe None
  }

  it should "read an image naming a directory, not a file, as no image" in {
    ScrapeImages.imageUrl(firstImg("""<img src="/cmsUploads/tmdbimage/images/">""")) shouldBe None
    ScrapeImages.namesAFile("https://rcks.pl") shouldBe false
    ScrapeImages.namesAFile("https://images.savoysystems.co.uk/RSW/1835364.jpg") shouldBe true
    ScrapeImages.namesAFile("https://bilety.kinokika.pl/uploads/event/?v=2") shouldBe false
    ScrapeImages.namesAFile("/uploads/event/3567/a.jpg") shouldBe false
  }

  it should "read a file name holding spaces as a file, as the box offices print them unencoded" in {
    // the posters' src on Kino Kika's, Kino Spektrum's and bilety.palac.art.pl's repertoire pages
    // (test/resources/fixtures/kino-kika/bilety.kinokika.pl, kino-spektrum/…/index.php, kino-kadr/bilety.palac.art.pl/.0)
    ScrapeImages.namesAFile("https://bilety.kinokika.pl/uploads/event/3567/FMSB plakat PL_HQ.jpg") shouldBe true
    ScrapeImages.namesAFile("https://bilety.kinospektrum.pl/uploads/event/25/Tajemniczy świat.jpg") shouldBe true
    ScrapeImages.namesAFile("https://bilety.palac.art.pl/uploads/event//dobrydzien plakat.jpeg") shouldBe true
    ScrapeImages.imageUrl(Jsoup.parse("""<img class="list-repertoire-image" src="/uploads/event/3567/FMSB plakat PL_HQ.jpg" />""",
      "https://bilety.kinokika.pl/").selectFirst("img")) shouldBe Some("https://bilety.kinokika.pl/uploads/event/3567/FMSB plakat PL_HQ.jpg")
  }

  "genreNames" should "title-case an all-lowercase genre and leave any other as it is" in {
    ScraperParse.genreNames(Seq("dramat", "Komedia romantyczna", "sci-fi")) shouldBe Seq("Dramat", "Komedia romantyczna", "Sci-Fi")
  }

  "youTubeWatchUrl" should "spell a YouTube embed as its watch URL, and take no other link" in {
    ScraperParse.youTubeWatchUrl("https://www.youtube.com/embed/abcDEF12345") shouldBe Some("https://www.youtube.com/watch?v=abcDEF12345")
    ScraperParse.youTubeWatchUrl("https://vimeo.com/123456") shouldBe None
    ScraperParse.canonicalTrailer("https://vimeo.com/123456") shouldBe Some("https://vimeo.com/123456")
  }
}
