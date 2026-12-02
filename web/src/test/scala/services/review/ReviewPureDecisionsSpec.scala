package services.review

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The pure halves of the review digest's candidates read, the review CLI's reports: values in, a value out, no file, store or logger. */
class ReviewPureDecisionsSpec extends AnyFlatSpec with Matchers {

  "parsing the candidates" should "skip the header, comments and blank lines, and read seven fields a line" in {
    val parsed = ReviewDigest.parseCandidates(Seq(ReviewDigest.CandidatesHeader, "# note", "  ", "uk\tVenue\tRaw Title\ttmdb:1\tA Film\tflagged\twhy"))
    parsed.map(i => (i.country, i.venue, i.rawTitle, i.filmTitle)) shouldBe Seq(("uk", "Venue", "Raw Title", Some("A Film")))
  }

  it should "refuse a line of the wrong width" in {
    an[IllegalArgumentException] should be thrownBy ReviewDigest.parseCandidates(Seq("uk\tonly two"))
  }

  "the queue command's limits" should "default to 50 and 170 and read what is given" in {
    ReviewLabelsCli.queueLimits(Nil) shouldBe (50 -> 170)
    ReviewLabelsCli.queueLimits(List("10", "x")) shouldBe (10 -> 170)
    ReviewLabelsCli.queueLimits(List("10", "20")) shouldBe (10 -> 20)
  }

  "the command line" should "parse to the command it names, usage for any other" in {
    import ReviewLabelsCli.Command
    Command.parse(List("import", "a.json")) shouldBe Command.Import("a.json")
    Command.parse(List("export")) shouldBe Command.Export(None)
    Command.parse(List("export", "j.tsv")) shouldBe Command.Export(Some("j.tsv"))
    Command.parse(List("queue", "10")) shouldBe Command.Queue(10, 170)
    Command.parse(List("import")) shouldBe Command.Usage
  }

  "TMDB's answer" should "be none for a durable refusal and a failure otherwise" in {
    TmdbPosterLookup.answer(scala.util.Failure(new tools.HttpStatusException(404, "GET", "u", None))) shouldBe None
    an[tools.HttpStatusException] should be thrownBy TmdbPosterLookup.answer(scala.util.Failure(new tools.HttpStatusException(429, "GET", "u", None)))
  }

  "an import report" should "count the answers added and name those already there" in {
    ReviewLabelsCli.importReport(Nil, 0) shouldBe "imported 0 of 0 answers (0 already there)"
  }
}
