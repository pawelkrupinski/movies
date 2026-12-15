package services.cinemas.uk

import _root_.tools.Equivalence
import models.UkRoster
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.WireMutations.sampled

import java.nio.file.{Files, Paths}
import java.time.LocalDate
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** The DTO rewrites read every recorded body, and an evenly spaced sample of its one-value mutations, as the hand lookups did. Delete with the frozen copies once landed. */
class UkWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  /** What a reader gives or that it threw (the wire rewrite fails on the same inputs, not always with the same exception class). */
  private def reading(name: String)(f: => Any): String = s"$name ${Try(f).fold(_ => "threw", _.toString)}"
  private def read(path: String) = Files.readString(Paths.get(path))
  private val Extra = Seq("", "{}", "[]", "null", "[1,\"a\",null,[]]", """{"events":[1]}""", """{"events":[{"title":"A (15)","start_date":"2026-12-06 19:00:00","id":"x"}]}""", """{"upcoming":[1]}""",
    """{"upcoming":[{"title":"A (15)","startDate":1796500000000,"tags":["a",1]}]}""", """{"upcoming":[{"title":"A","startDate":"1"}]}""", """{"total_pages":"2","events":[]}""")

  private def files(root: String): Seq[String] = {
    val stream = Files.walk(Paths.get(root))
    try stream.iterator().asScala.filter(Files.isRegularFile(_)).map(_.toString).toVector.sorted finally stream.close()
  }

  "EventsCalendarCinemaParser" should "read the recorded pages and their mutations as the hand lookups did" in {
    val cinema = UkRoster("TotnesCinema")
    for (path <- files("test/resources/fixtures/events-calendar"); today <- Seq(LocalDate.of(2026, 12, 5), LocalDate.of(2026, 1, 1))) {
      val body = read(path)
      val verdict = Equivalence.assertEquivalent(Iterator.single(body).++(sampled(body, 150)).++(Extra).toSeq,
        (b: String) => Seq(reading("films")(EventsCalendarCinemaParserFrozen.films(Seq(b), cinema, today)), reading("pages")(EventsCalendarCinemaParserFrozen.totalPages(b))),
        (b: String) => Seq(reading("films")(EventsCalendarCinemaParser.films(Seq(b), cinema, today)), reading("pages")(EventsCalendarCinemaParser.totalPages(b))), minimum = 50, show = _.take(80))
      info(s"events calendar ${path.split('/').takeRight(5).mkString("/")} $today: ${verdict.compared} compared, ${verdict.distinct} distinct readings")
    }
  }

  "SquarespaceCinemaParser.films" should "read the recorded collection and its mutations as the hand lookups did" in {
    val body   = read("test/resources/fixtures/rbc/rbcfilmtheatre.co.uk/all-listings.550cf10e.json")
    val cinema = UkRoster("RobertBurnsCentreFilmTheatre")
    for (today <- Seq(LocalDate.of(2026, 12, 4), LocalDate.of(2026, 1, 1))) {
      val verdict = Equivalence.assertEquivalent(Iterator.single(body).++(sampled(body, 500)).++(Extra).toSeq,
        (b: String) => Seq(reading("films")(SquarespaceCinemaParserFrozen.films(b, "https://rbcfilmtheatre.co.uk", cinema, today))),
        (b: String) => Seq(reading("films")(SquarespaceCinemaParser.films(b, "https://rbcfilmtheatre.co.uk", cinema, today))), minimum = 50, show = _.take(80))
      info(s"squarespace $today: ${verdict.compared} compared, ${verdict.distinct} distinct readings")
    }
  }

  private val Assignment = "var Events ="

  /** The page with its `var Events` literal swapped for `literal`: the literal is cut at its own closing brace, braces inside strings skipped. */
  private def literalOf(html: String): Option[(String, String, String)] = {
    val at = html.indexOf(Assignment)
    if (at < 0) None else {
      val start = html.indexOf('{', at)
      var (i, depth, inString) = (start, 0, false)
      var end = -1
      while (end < 0 && i < html.length) {
        val c = html.charAt(i)
        if (inString) { if (c == '\\') i += 1 else if (c == '"') inString = false }
        else if (c == '"') inString = true
        else if (c == '{') depth += 1
        else if (c == '}') { depth -= 1; if (depth == 0) end = i + 1 }
        i += 1
      }
      Option.when(end > 0)((html.substring(0, start), html.substring(start, end), html.substring(end)))
    }
  }

  "SavoyClient.parse" should "read every recorded What's On page and the mutations of the Events literals as the hand lookups did" in {
    val cinema = UkRoster("PhoenixCinemaEastFinchley")
    val base   = "https://example.test/Venue.dll/"
    val pages  = (files("test/resources/fixtures/savoy") ++ files("test/resources/fixtures/savoy-captures")).map(read).filter(_.contains(Assignment))
    val mutated = pages.flatMap(literalOf).flatMap { case (head, literal, tail) => sampled(literal, 12).map(m => head + m + tail) }
    for (today <- Seq(LocalDate.of(2026, 10, 13), LocalDate.of(2026, 1, 1))) {
      val verdict = Equivalence.assertEquivalent(pages ++ mutated ++ Extra.map(e => s"<script>var Events = $e </script>") :+ "<html></html>",
        (b: String) => Seq(reading("parse")(SavoyClientFrozen.parse(b, base, cinema, today))),
        (b: String) => Seq(reading("parse")(SavoyClient.parse(b, base, cinema, today))), minimum = 50, show = _.take(80))
      info(s"savoy $today: ${pages.size} pages, ${verdict.compared} compared, ${verdict.distinct} distinct readings")
    }
  }
}
