package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.TakeJudgements.Judgement
import services.identity.measures.{Resolution, ResolverDecision}

/** The hand judgements as the worker reads them ([[TakeJudgements]]): the file's rows, and the verdict they give a take. */
class TakeJudgementsSpec extends AnyFlatSpec with Matchers {

  "the judgements file" should "read the rows judging a film right or wrong, never an undecided one, a comment or the header" in {
    val lines = Seq(
      "# a comment",
      "country\tvenue\trawTitle\tfilm\tverdict\tstate\tscope\tfilmTitle\treason\tjudged\tevidence",
      "pl\t*\tLalka\ttmdb:2\tright\topen\t\tLalka\t\t2026-10-01\t",
      "pl\tKino Iluzjon\tLalka\ttmdb:9\twrong\tknown-wrong\tserved\tLalka\t\t2026-10-01\t",
      "de\t*\tMichael\ttmdb:3\tundecided\topen\tserved\tMichael\t\t2026-10-01\t")
    TakeJudgements.parse(lines.iterator) shouldBe Seq(Judgement("pl", "*", "Lalka", "tmdb:2", right = true),
      Judgement("pl", "Kino Iluzjon", "Lalka", "tmdb:9", right = false))
  }

  "a take's verdict" should "be its venue's or every venue's judgement of a film it is known by, a billing single-spaced" in {
    val index = new TakeJudgements.Index(Seq(Judgement("pl", "*", "Lalka", "tmdb:2", right = true),
      Judgement("pl", "Kino Iluzjon", "Lalka", "tmdb:9", right = true), Judgement("pl", "*", "Wersal", "tmdb:5", right = false)))
    index.verdict("Kino Muza", "Lalka", Set("tmdb:2")) shouldBe TakeJudgements.Verdict.Confirmed
    index.verdict("Kino Muza", " Lalka ", Set("tmdb:2")) shouldBe TakeJudgements.Verdict.Confirmed
    // another film in a database a judgement names the right film in: wrong
    index.verdict("Kino Muza", "Lalka", Set("tmdb:7")) shouldBe TakeJudgements.Verdict.Denied
    index.verdict("Kino Iluzjon", "Lalka", Set("tmdb:9")) shouldBe TakeJudgements.Verdict.Confirmed
    index.verdict("Kino Muza", "Wersal", Set("tmdb:5")) shouldBe TakeJudgements.Verdict.Denied
    index.verdict("Kino Muza", "Michael", Set("tmdb:3")) shouldBe TakeJudgements.Verdict.Unjudged
  }

  "a take judged wrong" should "be withdrawn from its own listing alone, the rest of its decision taking the film still" in {
    def key(venue: String, title: String) = models.ListingKey.Published(venue, title, None, Nil)
    val (tywyn, ilkley, other) = (key("Magic Lantern Tywyn", "Fallen Angels"), key("Ilkley Cinema", "Fallen Angels"), key("Kino Muza", "Lalka"))
    val pooled = ResolverDecision(Seq(tywyn, ilkley), Some(TmdbId(11220)), 0.9, ResolverDecision.Basis.PooledMatch, Nil)()
    val lalka  = ResolverDecision(Seq(other), Some(TmdbId(2)), 0.9, ResolverDecision.Basis.OwnMatch, Nil)()
    val resolution = Resolution(Seq(pooled, lalka), 2, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map.empty)
    val index = new TakeJudgements.Index(Seq(Judgement("uk", "Magic Lantern Tywyn", "Fallen Angels", "tmdb:11220", right = false)))
    val after = TakeJudgements.withdraw(resolution, index).decisions
    after.find(_.members.contains(ilkley)).map(d => (d.members, d.film, d.basis)) shouldBe Some((Seq(ilkley), Some(TmdbId(11220)), ResolverDecision.Basis.PooledMatch))
    after.find(_.members.contains(tywyn)).map(d => (d.members, d.film, d.basis)) shouldBe Some((Seq(tywyn), None, ResolverDecision.Basis.Withdrawn))
    after.find(_.members.contains(other)) shouldBe Some(lalka)
    TakeJudgements.withdraw(resolution, TakeJudgements.Index.Empty) shouldBe theSameInstanceAs(resolution)
  }

  it should "keep the judged listings of one decision together, one withdrawn decision, never one a listing" in {
    // Verify scrape recording #17 (run 42442828541): sixteen Multikinos' "Balet z Opery Paryskiej 2026-2027: Jezioro
    // łabędzie", one decision taking a film judged wrong for the billing at every venue, came out as SIXTEEN films where
    // production served one -- the withdrawal had regrouped them, which no judgement says.
    def key(venue: String) = models.ListingKey.Published(venue, "Jezioro łabędzie", None, Nil)
    val (a, b, c) = (key("Multikino Arkadia"), key("Multikino Złote Tarasy"), key("Multikino Ursynów"))
    val taken      = ResolverDecision(Seq(a, b, c), Some(TmdbId(1702782)), 0.4, ResolverDecision.Basis.OwnMatch, Nil)()
    val resolution = Resolution(Seq(taken), 1, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map.empty)
    val index = new TakeJudgements.Index(Seq(Judgement("pl", "*", "Jezioro łabędzie", "tmdb:1702782", right = false)))
    TakeJudgements.withdraw(resolution, index).decisions.map(d => (d.members, d.film, d.basis)) shouldBe
      Seq((Seq(a, b, c), None, ResolverDecision.Basis.Withdrawn))
  }

  "a billing" should "be normalised as the judgements key it, a no-break space and a run of spaces one space" in {
    TakeJudgements.normalise("Lalka") shouldBe "Lalka"
    TakeJudgements.normalise(" Lalka\u00a0 1968 ") shouldBe "Lalka 1968"
    TakeJudgements.normalise("ES  (ULRICH SCHAMONI)") shouldBe "ES (ULRICH SCHAMONI)"
  }

  "a billing" should "be keyed with every run of whitespace one space and none at its ends, a no-break space too" in {
    TakeJudgements.normalise("Lalka") shouldBe "Lalka"
    TakeJudgements.normalise("a  b") shouldBe "a b"
    TakeJudgements.normalise("a\tb") shouldBe "a b"
    TakeJudgements.normalise("a\u00a0b") shouldBe "a b"
    TakeJudgements.normalise("\u00a0a b") shouldBe "a b"
    TakeJudgements.normalise("a b\u00a0") shouldBe "a b"
  }

  "a film a venue's own judgement calls right" should "overrule every venue's calling it wrong" in {
    val wrongEverywhere = Judgement("pl", "*", "Lalka", "tmdb:9", right = false)
    val rightHere       = Judgement("pl", "Kino Iluzjon", "Lalka", "tmdb:9", right = true)
    TakeJudgements.decide(Set("tmdb:9"), Seq(wrongEverywhere, rightHere)) shouldBe TakeJudgements.Verdict.Confirmed
    TakeJudgements.decide(Set("tmdb:9"), Seq(wrongEverywhere)) shouldBe TakeJudgements.Verdict.Denied
  }

  "a take no judgement reaches" should "be unjudged: a judged film of another database than any it is known by, or no judgements at all" in {
    val rightInTmdb = Judgement("pl", "*", "Lalka", "tmdb:2", right = true)
    TakeJudgements.decide(Set("imdb:tt0111161"), Seq(rightInTmdb)) shouldBe TakeJudgements.Verdict.Unjudged
    TakeJudgements.Index.Empty.denied("Kino Muza", "Lalka") shouldBe Set.empty
  }
}
