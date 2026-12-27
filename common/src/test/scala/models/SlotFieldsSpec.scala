package models

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime

/** Each value here is one a recorded corpus (2026-10-01/04) carried to a served card. */
class SlotFieldsSpec extends AnyFlatSpec with Matchers {

  "SlotFields.countries" should "fold every spelling to the language's canonical one, once" in {
    SlotFields.countries(Seq("Belgia", "Niderlandy", "Netherlands", " "), Country.Poland.language) shouldBe Seq("Belgia", "Holandia")
    SlotFields.countries(Seq("USA", "Kanada", "Canada"), Country.Poland.language) shouldBe Seq("USA", "Kanada")
    SlotFields.countries(Seq("Niderlandy", "Netherlands"), Country.UnitedKingdom.language) shouldBe Seq("Netherlands")
  }

  "SlotFields.genres" should "read a list printed as one label as its genres" in {
    val pl = Country.Poland.language
    SlotFields.genres(Seq("Biograficzny/Muzyczny"), pl) shouldBe Seq("Biograficzny", "Muzyczny")
    SlotFields.genres(Seq("Animowany/Musical", "musical"), pl) shouldBe Seq("Animacja", "Musical")
    SlotFields.genres(Seq("Dramat, Komedia | Sci-Fi; "), pl) shouldBe Seq("Dramat", "Komedia", "Sci-Fi")
  }

  it should "spell each genre as the vocabulary does, one pill for Przygoda and Przygodowy" in {
    val pl = Country.Poland.language
    SlotFields.genres(Seq("przygoda", "akcja", "animacja", "dla dzieci"), pl) shouldBe Seq("Przygodowy", "Akcja", "Animacja", "Familijny")
    SlotFields.genres(Seq("Unknown", "Drama"), Country.UnitedKingdom.language) shouldBe Seq("Drama")
    SlotFields.genres(Seq("Przygodowy", "przygoda", "Sci-Fi", "Science Fiction"), pl) shouldBe Seq("Przygodowy", "Sci-Fi")
  }

  "SlotFields.url" should "make a link a venue printed followable, or drop it" in {
    SlotFields.url("https://www.amctheatres.com/showtimes/all/2026-10-16/AMC Riverview 14 GDX/all/146609294?affiliateCode=WWM") shouldBe
      Some("https://www.amctheatres.com/showtimes/all/2026-10-16/AMC%20Riverview%2014%20GDX/all/146609294?affiliateCode=WWM")
    SlotFields.url("https://prod5.agileticketing.net/websales/pages/ticketsearchcriteria.aspx?evtinfo=656236\\~cd61ed16&") shouldBe
      Some("https://prod5.agileticketing.net/websales/pages/ticketsearchcriteria.aspx?evtinfo=656236%5C~cd61ed16&")
    SlotFields.url("https:\\\\omniwebticketing9.com\\marquee\\wytheville\\?schdate=2026-12-17&perfix=70777") shouldBe
      Some("https://omniwebticketing9.com/marquee/wytheville/?schdate=2026-12-17&perfix=70777")
    SlotFields.url("/screen-3", Some("https://woodstocktheatre.org/movies/dune")) shouldBe Some("https://woodstocktheatre.org/screen-3")
    SlotFields.url("/app/assets/movie/zieS.jpg", Some("https://www.kinoroma.zabrze.pl/repertuar")) shouldBe
      Some("https://www.kinoroma.zabrze.pl/app/assets/movie/zieS.jpg")
    SlotFields.url("  https://kino.pl/film  ") shouldBe Some("https://kino.pl/film")
    SlotFields.url("/screen-3") shouldBe None
    SlotFields.url("") shouldBe None
    SlotFields.url(" ") shouldBe None
    SlotFields.url("https://roxyulverston.co.uk/book/<perdcode>?") shouldBe None
    SlotFields.url("https://-/checkout/showing/474882") shouldBe None
    SlotFields.url("https:///kup") shouldBe None
    SlotFields.url("javascript:buy()") shouldBe None
    SlotFields.url("https://www.Rose Theatre Starlight Room") shouldBe None
  }

  private def at(url: Option[String], room: Option[String] = None, format: List[String] = Nil) =
    Showtime(LocalDateTime.of(2026, 10, 6, 10, 0), url, room, format)

  "SlotFields.showtimes" should "keep a screening the listing printed twice once, and parallel screens apart" in {
    val booked = at(Some("https://bilety24.pl/kino/1231-lalka-165320?id=997261"))
    SlotFields.showtimes(Seq(booked, at(Some("https://www.bilety24.pl#"))), None) shouldBe Seq(booked)
    SlotFields.showtimes(Seq(at(Some("https://www.syndicatedbk.com")), booked), None) shouldBe Seq(booked)
    SlotFields.showtimes(Seq(booked, booked, at(None)), None) shouldBe Seq(booked)
    SlotFields.showtimes(Seq(at(None), at(None)), None) shouldBe Seq(at(None))
    val screen1 = at(Some("https://ticketing.com/sales/SCOBAR/book?perfcode=140025"))
    val screen2 = at(Some("https://ticketing.com/sales/SCOBAR/book?perfcode=140026"))
    SlotFields.showtimes(Seq(screen1, screen2), None) shouldBe Seq(screen1, screen2)
    SlotFields.showtimes(Seq(at(None, format = List("2D")), at(None, format = List("IMAX"))), None) should have size 2
    SlotFields.showtimes(Seq(at(None, room = Some("1")), at(None, room = Some("2"))), None) should have size 2
    SlotFields.showtimes(Seq(at(Some("/kup/1"))), Some("https://kino.pl/film/lalka")) shouldBe Seq(at(Some("https://kino.pl/kup/1")))
    SlotFields.showtimes(Seq(at(Some(""))), None) shouldBe Seq(at(None))
  }

  it should "keep the listing's order across slots, a slot printed once among them, and hand back a served link's showtime as it is" in {
    def later(url: Option[String]) = Showtime(LocalDateTime.of(2026, 10, 6, 21, 0), url)
    val booked = at(Some("https://kino.pl/kup/1"))
    val other  = at(Some("https://kino.pl/kup/2"))
    val lone   = later(Some("https://kino.pl"))
    SlotFields.showtimes(Seq(lone, at(Some("https://kino.pl")), booked, other, booked, at(None)), None) shouldBe Seq(lone, booked, other)
    SlotFields.showtimes(Seq(later(None), at(Some("https://b.kino.pl")), later(Some("https://a.kino.pl")), at(Some("https://a.kino.pl"))), None) shouldBe
      Seq(later(Some("https://a.kino.pl")), at(Some("https://a.kino.pl")))
    val served = SlotFields.showtimes(Seq(booked, lone), None)
    assert(served.head eq booked)
    assert(served(1) eq lone)
  }

  "SlotFields.plain" should "take http(s) and a plain host, then only characters a URL may hold" in {
    SlotFields.plain("https://kino.pl") shouldBe true
    SlotFields.plain("http://kino.pl") shouldBe true
    SlotFields.plain("https://kino.pl/") shouldBe true
    SlotFields.plain("https://kino.pl?x=1") shouldBe true
    SlotFields.plain("https://kino.pl#top") shouldBe true
    SlotFields.plain("https://k") shouldBe true
    SlotFields.plain("https://a-b.c.d/p") shouldBe true
    SlotFields.plain("https://A1.b9/p") shouldBe true
    SlotFields.plain("HTTPS://kino.pl") shouldBe false
    SlotFields.plain("ftp://kino.pl") shouldBe false
    SlotFields.plain("https:/kino.pl") shouldBe false
    SlotFields.plain("https://") shouldBe false
    SlotFields.plain("http://") shouldBe false
    SlotFields.plain("") shouldBe false
    SlotFields.plain("https://-kino.pl") shouldBe false
    SlotFields.plain("https://.kino.pl") shouldBe false
    SlotFields.plain("https://kino.pl:8080/x") shouldBe false
    SlotFields.plain("https://kino_pl/x") shouldBe false
    SlotFields.plain("https://user@kino.pl") shouldBe false
    SlotFields.plain("https://kino.pl\\x") shouldBe false
  }

  it should "judge each character of a host: letters, digits, dot and hyphen only" in {
    ('\u0000' to '\u007f').foreach { c =>
      // a character that ends the host ("/", "?", "#") leaves a path of plain characters behind: plain too
      val host = c.isLetterOrDigit && c < '\u0080' || ".-/?#".contains(c)
      withClue(s"host char ${c.toInt}: ") {
        // a host's first character is never a hyphen or a dot, so the character stands second
        SlotFields.plain(s"https://a${c}b/p") shouldBe host
      }
    }
  }

  it should "judge each character of a path: printable ASCII but a quote, an angle bracket or one a URL escapes" in {
    ('\u0000' to '\u0100').foreach { c =>
      val allowed = c > ' ' && c < '\u007f' && !"\"<>".contains(c) && !" \\|^`{}".contains(c)
      withClue(s"path char ${c.toInt}: ") {
        SlotFields.plain(s"https://kino.pl/a${c}b") shouldBe allowed
      }
    }
    SlotFields.plain("https://kino.pl/a\u007fb") shouldBe false
    SlotFields.plain("https://kino.pl/a~b") shouldBe true
  }

  "SlotFields.url" should "repair what plain refuses, and answer what is plain as it is" in {
    SlotFields.url("https://kino.pl/film") shouldBe Some("https://kino.pl/film")
    SlotFields.url("HTTPS:\\\\kino.pl\\film") shouldBe Some("HTTPS://kino.pl/film")
    SlotFields.url("http:\\\\kino.pl\\film") shouldBe Some("http://kino.pl/film")
    SlotFields.url("HTTP://kino.pl/a b") shouldBe Some("HTTP://kino.pl/a%20b")
    SlotFields.url("http://kino.pl/a|b^c`d{e}f") shouldBe Some("http://kino.pl/a%7Cb%5Ec%60d%7Be%7Df")
    SlotFields.url("https:/kino.pl/film") shouldBe None
    SlotFields.url("https://kino.pl:8080/x") shouldBe Some("https://kino.pl:8080/x")
  }

  it should "resolve a path or a query against the venue's page, and refuse a base that is no link" in {
    SlotFields.url("?id=5", Some("https://kino.pl/film/lalka")) shouldBe Some("https://kino.pl/film/?id=5")
    SlotFields.url("/kup/5", Some("https://kino.pl/film/lalka")) shouldBe Some("https://kino.pl/kup/5")
    SlotFields.url("kup/5", Some("https://kino.pl/film/lalka")) shouldBe None
    SlotFields.url("/kup/5", Some("kino.pl")) shouldBe None
    SlotFields.url("/kup/5", Some("https://-/x")) shouldBe None
    SlotFields.url(Some("/kup/5"), Some("https://kino.pl/film")) shouldBe Some("https://kino.pl/kup/5")
    SlotFields.url(None, Some("https://kino.pl/film")) shouldBe None
  }

  "SlotFields.followable" should "need http(s), nothing a URL may not hold and a host" in {
    SlotFields.followable("https://kino.pl/x") shouldBe true
    SlotFields.followable("HTTP://kino.pl/x") shouldBe true
    SlotFields.followable("https:\\\\kino.pl") shouldBe false
    SlotFields.followable("ftp://kino.pl") shouldBe false
    SlotFields.followable("https://kino.pl/a b") shouldBe false
    SlotFields.followable("https://kino.pl/a\tb") shouldBe false
    SlotFields.followable("https://kino.pl/a\"b") shouldBe false
    SlotFields.followable("https://kino.pl/a<b") shouldBe false
    SlotFields.followable("https://kino.pl/a>b") shouldBe false
    " \\|^`{}".foreach(c => SlotFields.followable(s"https://kino.pl/a${c}b") shouldBe false)
    SlotFields.followable("https://-/x") shouldBe false
    SlotFields.followable("https:///x") shouldBe false
    SlotFields.followable("") shouldBe false
  }

  "SlotFields.specific" should "name one page: a path beyond the root, or a query" in {
    SlotFields.specific("https://kino.pl/film") shouldBe true
    SlotFields.specific("https://kino.pl/?id=1") shouldBe true
    SlotFields.specific("https://kino.pl?id=1") shouldBe true
    SlotFields.specific("https://kino.pl/") shouldBe false
    SlotFields.specific("https://kino.pl") shouldBe false
    SlotFields.specific("https://kino.pl#") shouldBe false
    SlotFields.specific("https://kino.pl/?") shouldBe false
    SlotFields.specific("not a url") shouldBe false
  }

  "SlotFields.showtimes" should "stand a slot's copies for the lowest-ranked link when none is specific, and the defined link before none" in {
    val none  = at(None)
    val home1 = at(Some("https://b.kino.pl"))
    val home2 = at(Some("https://a.kino.pl"))
    SlotFields.showtimes(Seq(none, home1, home2), None) shouldBe Seq(home2)
    SlotFields.showtimes(Seq(home1, home2), None) shouldBe Seq(home2)
    SlotFields.showtimes(Seq(home2, none), None) shouldBe Seq(home2)
  }
}
