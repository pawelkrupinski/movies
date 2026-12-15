package services.cinemas.uk

import _root_.tools.Equivalence
import models.UkRoster
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.WireMutations.sampled

import scala.util.Try

import java.nio.file.{Files, Paths}
import java.time.LocalDate

/** The DTO rewrites read every recorded body, and an evenly spaced sample of its one-value mutations, as the hand lookups did. Delete with the frozen copies once landed. */
class UkWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  /** What a reader gives or that it threw (the wire rewrite fails on the same inputs, not always with the same exception class). */
  private def reading(name: String)(f: => Any): String = s"$name ${Try(f).fold(_ => "threw", _.toString)}"
  private def read(path: String) = Files.readString(Paths.get(path))
  private val Extra = Seq("", "{}", "[]", "null", "[1,\"a\",null,[]]", """{"movies":[1],"response":"success"}""", """{"response":"success","movies":[{"ScheduledFilmId":"a","Title":"T","show_times":[{"CinemaId":"1","SessionId":"s","Showtime":"2026-12-04T10:00:00"}]}]}""",
    """{"events":[1]}""", """{"events":[{"title":"A","date":{}}]}""", """{"events":[{"title":"A"}]}""", """[{"id":"x"},3]""", """[{"content":5,"link":[]}]""")

  "PicturehouseParser.parse" should "read the recorded schedule and its mutations as the hand lookups did" in {
    val body = read("test/resources/fixtures/picturehouse/www.picturehouses.com/api/scheduled-movies-ajax.json")
    val verdict = Equivalence.assertEquivalent(Iterator.single(body).++(sampled(body)).++(Extra).toSeq,
      (b: String) => Seq(reading("parse")(PicturehouseParserFrozen.parse(b))), (b: String) => Seq(reading("parse")(PicturehouseParser.parse(b))), minimum = 50, show = _.take(80))
    info(s"picturehouse: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  "WooCommerceCinemaParser" should "read the recorded pages and categories and their mutations as the hand lookups did" in {
    val dir      = "test/resources/fixtures/woocommerce/northbayplayhouse.co.uk/wp-json/wp/v2/"
    val products = read(dir + "product.16e21c1f.json")
    val category = read(dir + "product_cat.9d201123.json")
    val cinema   = UkRoster("HollywoodPlazaScarborough")
    val today    = LocalDate.of(2026, 12, 4)
    val pages = Iterator.single(products).++(sampled(products)).++(Extra).toSeq
    val verdict = Equivalence.assertEquivalent(pages,
      (b: String) => Seq(reading("films")(WooCommerceCinemaParserFrozen.films(Seq(b, b), cinema, today)), reading("size")(WooCommerceCinemaParserFrozen.size(b))),
      (b: String) => Seq(reading("films")(WooCommerceCinemaParser.films(Seq(b, b), cinema, today)), reading("size")(WooCommerceCinemaParser.size(b))), minimum = 50, show = _.take(80))
    info(s"woocommerce products: ${verdict.compared} pages compared, ${verdict.distinct} distinct readings")
    val categories = Equivalence.assertEquivalent(Iterator.single(category).++(sampled(category)).++(Extra).toSeq,
      (b: String) => Seq(reading("category")(WooCommerceCinemaParserFrozen.categoryId(b))), (b: String) => Seq(reading("category")(WooCommerceCinemaParser.categoryId(b))), minimum = 20, show = _.take(80))
    info(s"woocommerce categories: ${categories.compared} compared, ${categories.distinct} distinct readings")
  }

  "GwynHallParser.films" should "read the recorded list and its mutations as the hand lookups did" in {
    val body   = read("test/resources/fixtures/gwyn-hall/gwynhall.com/wp-json/bigwave-events/v1/events.json")
    val cinema = UkRoster("GwynHallNeath")
    val today  = LocalDate.of(2026, 12, 5)
    val verdict = Equivalence.assertEquivalent(Iterator.single(body).++(sampled(body, 600)).++(Extra).toSeq,
      (b: String) => Seq(reading("films")(GwynHallParserFrozen.films(b, cinema, today))), (b: String) => Seq(reading("films")(GwynHallParser.films(b, cinema, today))), minimum = 50, show = _.take(80))
    info(s"gwyn hall: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }
}
