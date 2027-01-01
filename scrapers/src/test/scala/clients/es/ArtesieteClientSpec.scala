package clients.es

import clients.tools.{FakeHttpFetch, RecordArtesiete, WebediaVenues}
import models.{Cinema, CinemaMovie, SpanishRoster}
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.es.{ArtesieteClient, ArtesieteParser}

import java.time.{LocalDate, LocalDateTime}

/**
 * Replays Artesiete La Torre's (Zaragoza) whole scrape from disk — its venue page as
 * recorded 2026-10-12 by `clients.tools.RecordArtesiete`, cut to the
 * `:fullsessionsinfo` prop the parser reads (the page's other props carry the
 * chain's back-office credentials and are never checked in).
 */
class ArtesieteClientSpec extends AnyFlatSpec with Matchers with OptionValues with _root_.clients.tools.FilmsByTitle {

  private val LaTorre: Cinema =
    WebediaVenues.at(SpanishRoster.theaterIdByCinema, RecordArtesiete.TheaterId)

  protected val films: Seq[CinemaMovie] =
    new ArtesieteClient(new FakeHttpFetch("artesiete", strict = true), RecordArtesiete.Page, LaTorre).fetch()


  "fetch" should "turn the page's sessions into one row per film, every row on the venue" in {
    films should have size 19
    films.map(_.cinema).toSet shouldBe Set(LaTorre)
    films.flatMap(_.showtimes) should have size 121
  }

  it should "reach as far as the venue sells — two months out" in {
    val days = films.flatMap(_.showtimes).map(_.dateTime.toLocalDate).distinct.sorted
    days.head shouldBe LocalDate.of(2026, 10, 12)
    days.last shouldBe LocalDate.of(2026, 12, 20)
    days should have size 14
  }

  it should "carry each session's room, format and booking page" in {
    val doomsday = film("VENGADORES: DOOMSDAY")
    val session  = doomsday.showtimes.find(s => s.dateTime == LocalDateTime.of(2026, 12, 17, 17, 0) && s.room.contains("Sala 05")).value
    session.format shouldBe List("INFINITY")
    session.bookingUrl.value shouldBe "https://latorre.artesiete.es/Session/21/21/15900/VENGADORES%3A%20DOOMSDAY/77310"
    doomsday.showtimes.map(_.format).distinct should contain (List("3D", "4K", "ATMOS"))
  }

  it should "carry the film's sheet off its sessions" in {
    val doomsday = film("VENGADORES: DOOMSDAY")
    doomsday.movie.originalTitle.value shouldBe "Avengers: Doomsday"
    doomsday.movie.runtimeMinutes.value shouldBe 165
    doomsday.posterUrl.value shouldBe "https://latorre.artesiete.es/Posters/avengersdoomsday.jpg"
    doomsday.externalIds shouldBe Map("artesiete" -> "15900")
    doomsday.ageRating shouldBe None   // "Pendiente de Calificacion"
    // `FechaEstreno` is the Spanish opening, a re-release's too: an upper bound, never the film's year.
    doomsday.movie.releaseYear shouldBe None
    doomsday.movie.releaseYearUpperBound.value shouldBe 2026
    film("VENGADORES: ENDGAME").movie.releaseYearUpperBound.value shouldBe 2026
  }

  it should "tag an original-version session with its version" in {
    film("LA OTRA MADRE").showtimes.map(_.format) should contain (List("VOSE"))
  }

  "formatTokens" should "read the chain's composed format words, dropping the baseline" in {
    ArtesieteParser.formatTokens("Digital") shouldBe Nil
    ArtesieteParser.formatTokens("4K Laser Atmos 3D") shouldBe List("3D", "4K", "LASER", "ATMOS")
    ArtesieteParser.formatTokens("Láser VO ") shouldBe List("LASER", "VO")
    ArtesieteParser.formatTokens("Digital VO") shouldBe List("VO")
    ArtesieteParser.formatTokens("INGLES SUB ESPANOL") shouldBe List("VOSE")
    ArtesieteParser.formatTokens("Infinity Vision") shouldBe List("INFINITY")
    ArtesieteParser.formatTokens("Hora Silenciosa") shouldBe Nil
  }

  "a film page's '-' placeholder" should "read as no cast and no trailer, never a cast member named '-'" in {
    val fan     = SpanishRoster.theaterIdByCinema.keys.find(_.displayName == "Artesiete Fan").value
    // captured 2026-12-05: the ballet relay's sheet sends "Interpretes":"-"
    val romeo = new ArtesieteClient(new FakeHttpFetch("artesiete", strict = true), "https://fan.artesiete.es/Cine/4/Artesiete-Fan", fan).fetch()
      .find(_.movie.title == "ROMEO Y JULIETA (BALLET LIVE)").value
    romeo.cast shouldBe empty
    romeo.trailerUrl shouldBe None
    romeo.synopsis.value should startWith ("Ballet en directo")
  }

  "films" should "fail a page that carries no sessions prop, and read an empty one as nothing on sale" in {
    an[IllegalStateException] should be thrownBy ArtesieteParser.films("<html>mantenimiento</html>", "https://x.artesiete.es", LaTorre)
    ArtesieteParser.films("<div :fullsessionsinfo='[]'></div>", "https://x.artesiete.es", LaTorre) shouldBe empty
  }

  // ── The page's sessions prop read session by session, from a small page of the recorded prop's shape ──

  private def page(sessions: String) = s"""<div :fullsessionsinfo='[$sessions]'></div>"""
  private def session(fields: String) = s"""{"ID_Espectaculo":"1","Titulo":"Film","HoraReal":"2026-10-12 17:00:00"$fields}"""
  private def filmsOf(sessions: String*) = ArtesieteParser.films(page(sessions.mkString(",")), "https://x.artesiete.es", LaTorre)

  "films" should "say what the page was when it carries no sessions prop, and which film has no title" in {
    val noProp = the [IllegalStateException] thrownBy ArtesieteParser.films("<html>" + "x" * 300, "https://x.artesiete.es", LaTorre)
    noProp.getMessage shouldBe "Artesiete page carries no sessions: <html>" + "x" * 194
    val untitled = the [IllegalStateException] thrownBy filmsOf("""{"ID_Espectaculo":"7","HoraReal":"2026-10-12 17:00:00"}""")
    untitled.getMessage shouldBe "Artesiete film 7 has no title"
  }

  it should "leave out a session the web hides, and keep one that does not say" in {
    val shown = filmsOf(
      """{"ID_Espectaculo":"1","Titulo":"Visible","VisibleEnWeb":"1","HoraReal":"2026-10-12 17:00:00"}""",
      """{"ID_Espectaculo":"2","Titulo":"Hidden","VisibleEnWeb":"0","HoraReal":"2026-10-12 17:00:00"}""",
      """{"ID_Espectaculo":"3","Titulo":"Silent","HoraReal":"2026-10-12 17:00:00"}""")
    shown.map(_.movie.title) shouldBe Seq("Silent", "Visible")
  }

  it should "unescape the prop as an attribute value: a reference without its semicolon stays" in {
    filmsOf("""{"ID_Espectaculo":"1","Titulo":"a&copy=b","HoraReal":"2026-10-12 17:00:00"}""").map(_.movie.title) shouldBe Seq("a&copy=b")
  }

  it should "read a runtime only when it is positive, a session without a format as no format and a room-less session first" in {
    filmsOf(session(""","Duracion":"0"""")).head.movie.runtimeMinutes shouldBe None
    filmsOf(session(""","Duracion":"1"""")).head.movie.runtimeMinutes shouldBe Some(1)
    filmsOf(session("")).head.showtimes.map(_.format) shouldBe Seq(Nil)
    filmsOf(session(""","NombreSala":"B""""), session(""","NombreSala":"A""""), session("")).head.showtimes.map(_.room) shouldBe Seq(None, Some("A"), Some("B"))
  }

  it should "link the film page with its title percent-encoded and its inverted marks dropped" in {
    filmsOf("""{"ID_Espectaculo":"5","Titulo":"¿Qué? hora","HoraReal":"2026-10-12 17:00:00"}""").head.filmUrl shouldBe Some("https://x.artesiete.es/FilmPage/5/Qu%C3%A9%20hora")
  }

  "formatTokens" should "read VOSE from the word itself as from SUB" in {
    ArtesieteParser.formatTokens("Digital VOSE") shouldBe List("VOSE")
    ArtesieteParser.formatTokens("Digital SUB") shouldBe List("VOSE")
  }
}
