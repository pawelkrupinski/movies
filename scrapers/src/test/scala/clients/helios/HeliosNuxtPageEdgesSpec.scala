package clients.helios

import models.CinemaMovie
import org.scalatest.OptionValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.pl.{HeliosNuxt, HeliosVenues}
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.LocalDateTime

/** The edges of the NUXT IIFE reader that one recorded repertoire page cannot reach: where the blob is found in the
 *  page, a values list that itself holds `}(`, `))` or `(function(`, an `undefined` value, parameter-referenced ids,
 *  and a truncated page. The page below is the real blob's shape cut down to three films. */
class HeliosNuxtPageEdgesSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val config  = HeliosVenues.Poznan
  private val baseUrl = config.baseUrl

  private def movies(html: String): Seq[CinemaMovie] = HeliosNuxt.buildMovies(html, config, titleNormalizer)

  // a = a title, b = a slug, c = a numeric id, d = a non-numeric id, e = a print release, f = a value that holds the
  // IIFE's own punctuation, g = an `undefined` parameter
  private val parameters = "a,b,c,d,e,f,g"
  private val values =
    """"Film A","film-a","1234","ab1","2D\u002FNAP","x}(y))z (function(",undefined"""

  private val body =
    """return {data:[{movies:[{x:1,id:c,sourceId:"s1",title:a,titleOriginal:"Orig A",slug:b,duration:100,""" +
      """posterPhoto:{url:"https:\u002F\u002Fimg\u002Fa.jpg"}},""" +
      """{x:2,id:d,sourceId:"s2",title:"Bad",titleOriginal:"",slug:"bad"},""" +
      """{x:3,id:4321,sourceId:"s3",title:"Film A",titleOriginal:"",slug:"film-a2"}],""" +
      """screenings:{"2026-06-08":{""" +
      """m4321:{screenings:[{timeFrom:"2026-06-08 13:00:00",saleTimeTo:z,sourceId:"scr1",cinemaSourceId:d,settings:[],""" +
      """moviePrint:{printType:1,printRelease:e}}]},""" +
      """m1234:{screenings:[{timeFrom:"2026-06-08 15:00:00",saleTimeTo:z,sourceId:"scr2",cinemaSourceId:d,settings:[],""" +
      """moviePrint:{printRelease:"3D"}}]},""" +
      """m7777:{screenings:[{timeFrom:"2026-06-08 17:00:00",saleTimeTo:z,sourceId:"scr3",cinemaSourceId:d,settings:[],""" +
      """movie:{id:7777,title:"Embedded",titleOriginal:"EO",slug:"emb",duration:95,posterPhoto:{url:"https:\u002F\u002Fimg\u002Fe.jpg"}},""" +
      """moviePrint:{printRelease:"2D"}}]},""" +
      """m8888:{screenings:[{timeFrom:"2026-06-08 19:00:00",saleTimeTo:z,sourceId:"scr4",cinemaSourceId:d,settings:[],""" +
      """movie:{id:d,title:"NoId",titleOriginal:"NO",slug:"noid",duration:90},moviePrint:{printRelease:"2D"}}]}}}}]}"""

  private def page(parameters: String, body: String, values: String): String =
    s"window.__NUXT__=(function($parameters){$body}($values))"

  private val blob = page(parameters, body, values)

  private def byTitle(all: Seq[CinemaMovie]) = all.map(cm => cm.movie.title -> cm).toMap

  "HeliosNuxt.buildMovies" should "read a blob that starts the page, its values holding the IIFE's own punctuation" in {
    val all = byTitle(movies(blob))
    all.keySet shouldBe Set("Film A", "Embedded", "NoId")
    val filmA = all("Film A")
    filmA.showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 6, 8, 13, 0), LocalDateTime.of(2026, 6, 8, 15, 0))
    filmA.showtimes.map(_.bookingUrl) shouldBe Seq(
      Some(s"https://bilety.helios.pl/screen/scr1?cinemaId=${config.sourceId}"),
      Some(s"https://bilety.helios.pl/screen/scr2?cinemaId=${config.sourceId}"))
    filmA.showtimes.map(_.format) shouldBe Seq(List("2D", "NAP"), List("3D"))
  }

  it should "take the runtime, poster and original title of the entry that states them, not the first of a title's entries" in {
    val filmA = byTitle(movies(blob))("Film A")
    filmA.movie.runtimeMinutes shouldBe Some(100)
    filmA.movie.originalTitle  shouldBe Some("Orig A")
    filmA.posterUrl            shouldBe Some("https://img/a.jpg")
    filmA.filmUrl              shouldBe Some(s"$baseUrl/filmy/film-a2-4321")
  }

  it should "read a film only a screening's own movie block describes, linking its page by id when it has one" in {
    val all = byTitle(movies(blob))
    all("Embedded").filmUrl              shouldBe Some(s"$baseUrl/filmy/emb-7777")
    all("Embedded").movie.runtimeMinutes shouldBe Some(95)
    all("Embedded").movie.originalTitle  shouldBe Some("EO")
    all("Embedded").posterUrl            shouldBe Some("https://img/e.jpg")
    all("NoId").filmUrl                  shouldBe Some(s"$baseUrl/filmy/noid")
  }

  it should "leave out a film whose id parameter is not numeric" in {
    byTitle(movies(blob)).keySet should not contain "Bad"
  }

  it should "find the blob last in the page, not a first mention of it" in {
    val decoy = """<script>window.__NUXT__={};(function(q){return 1}(2))</script><script>"""
    byTitle(movies(decoy + blob)).keySet shouldBe Set("Film A", "Embedded", "NoId")
  }

  it should "read the page whose values list has no closing parentheses" in {
    // values with no `))`: parameters stay unresolved, the literal film still reads
    val literal = page("a", body.replace("title:a", """title:"Film A"""").replace("id:c", "id:1234").replace("slug:b", """slug:"film-a""""), "1") .stripSuffix("))") + ")"
    byTitle(movies(literal)).keySet should contain ("Film A")
  }

  it should "read nothing from a page without a complete IIFE" in {
    movies("window.__NUXT__={}") shouldBe empty
    movies("window.__NUXT__=(function(a,b") shouldBe empty
    movies("window.__NUXT__=(function(a){return 1") shouldBe empty
    movies("<html></html>") shouldBe empty
    movies("window.__NUXT__=(a){x}(1)") shouldBe empty
    movies("window.__NUXT__=(function(a)}(1))") shouldBe empty
    movies("window.__NUXT__=(function(a){x}") shouldBe empty
  }

  it should "read what a truncated page still holds without running past its end" in {
    val truncated = s"window.__NUXT__=(function(a){return {screenings:{" + """"2026-06-08":{m1:{screenings:[{timeFrom:"2026-06-08 13:00:00",saleTimeTo:z,sourceId:"s1",""" + "}(1))"
    noException should be thrownBy movies(truncated)
  }
  // x1 = a numeric id named by a parameter whose own name holds a digit, x2 = an id parameter that is half digits
  private val eventPage = page("a,b,z,x1,x2",
    """return {data:[{movies:[{x:1,id:4321,sourceId:"s3",title:"Film X",titleOriginal:"",slug:"film-x",duration:90},""" +
      """{x:2,name:a,slug:b,duration:100,_id:"e55"},{x:3,name:a,slug:b,_id:"m4321"},""" +
      """{x:4,id:x1,sourceId:"s4",title:"Film N",titleOriginal:"",slug:"film-n"},""" +
      """{x:5,id:x2,sourceId:"s5",title:"Film H",titleOriginal:"",slug:"film-h"}],""" +
      """screenings:{"2026-06-08":{""" +
      """m4321:{screenings:[{timeFrom:"2026-06-08 13:00:00",saleTimeTo:z,sourceId:"scr1",moviePrint:{printRelease:"2D"}}]},""" +
      """e55:{screenings:[{timeFrom:"2026-06-08 15:00:00",saleTimeTo:z,sourceId:"scr2",moviePrint:{printRelease:"2D"}}]},""" +
      """m5678:{screenings:[{timeFrom:"2026-06-08 17:00:00",saleTimeTo:z,sourceId:"scr3",moviePrint:{printRelease:"2D"}}]},""" +
      """m7777:{screenings:[{timeFrom:"2026-06-08 19:00:00",saleTimeTo:z,sourceId:"scr4",""" +
      """movie:{duration:95,id:x2,title:"Half",titleOriginal:"",slug:"half"},moviePrint:{printRelease:"2D"}}]},""" +
      """m7778:{screenings:[{timeFrom:"2026-06-08 21:00:00",saleTimeTo:z,sourceId:"scr5",""" +
      """movie:{duration:95,id:7778,title:"Lead",titleOriginal:"",slug:"lead"},moviePrint:{printRelease:"2D"}}]}}}}]}""",
    """"Evt","evt","t","5678","12ab"""")

  it should "link an event by its own id from its entry, leaving a film whose id a later entry repeats as a film" in {
    val all = byTitle(movies(eventPage))
    all("Evt").filmUrl      shouldBe Some(s"$baseUrl/wydarzenie/evt-55")
    all("Film X").filmUrl   shouldBe Some(s"$baseUrl/filmy/film-x-4321")
    all("Evt").movie.runtimeMinutes shouldBe Some(100)
  }

  it should "name a film by the digits an id parameter holds, and by no id a parameter of half digits" in {
    val all = byTitle(movies(eventPage))
    all("Film N").filmUrl  shouldBe Some(s"$baseUrl/filmy/film-n-5678")
    all.keySet should not contain "Film H"
    all("Half").filmUrl    shouldBe Some(s"$baseUrl/filmy/half")
  }

  it should "link an embedded film by the id its own block states, not by the first value after a colon" in {
    byTitle(movies(eventPage))("Lead").filmUrl shouldBe Some(s"$baseUrl/filmy/lead-7778")
  }
}
