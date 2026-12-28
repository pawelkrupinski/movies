package services.identity

import models.{ListingKey, TmdbId}
import org.scalacheck.Gen
import services.identity.measures.{DecisionTrace, ResolverDecision}
import services.identity.vocabulary.{CandidateQuery, Question, VoterFamily}

/** The drawn texts the codec property specs share: up to eight characters from accents, CJK, emoji, a no-break space,
 *  a quote and a space, so every stored text meets what a title or a name can hold. */
object CodecGenerators {
  val genText: Gen[String] =
    Gen.choose(0, 8).flatMap(Gen.listOfN(_, Gen.oneOf("a", "Z", "0", " ", "\u00a0", "|", "\"", "\\", "é", "ł", "日", "🎬", "$"))).map(_.mkString)

  /** None to three texts. */
  val genTexts: Gen[Seq[String]] = Gen.choose(0, 3).flatMap(Gen.listOfN(_, genText))

  val genNative: Gen[ListingKey] = for { v <- genText; p <- genText; r <- genText } yield ListingKey.Native(v, p, r)

  val genPublished: Gen[ListingKey] = for {
    v <- genText; r <- genText
    y <- Gen.option(Gen.oneOf(Gen.choose(Int.MinValue, Int.MaxValue), Gen.oneOf(0, -1, 1999, Int.MaxValue)))
    ds <- Gen.choose(0, 3).flatMap(Gen.listOfN(_, genText))
  } yield ListingKey.Published(v, r, y, ds)

  val genKey: Gen[ListingKey] = Gen.oneOf(genNative, genPublished)

  val genFilm: Gen[TmdbId] = Gen.oneOf(Gen.choose(Int.MinValue, Int.MaxValue), Gen.oneOf(0, -1, 1, Int.MaxValue)).map(TmdbId(_))

  val genQuery: Gen[CandidateQuery] = genText.flatMap(text => Gen.oneOf(
    CandidateQuery.Title(text), CandidateQuery.Director(text), CandidateQuery.Imdb(text), CandidateQuery.ImdbTitled(text), CandidateQuery.TitleCredit(text)))

  val genQuestion: Gen[Question] = Gen.oneOf(
    genQuery.map(Question.Candidate(_)), genFilm.map(Question.FilmRecord(_)), genKey.map(Question.VenuePage(_)),
    Gen.zip(Gen.oneOf(VoterFamily.values.toSeq), genText).map { case (family, text) => Question.Family(family, text) })

  val genFallback: Gen[ResolverDecision.Fallback] = for {
    source <- genText; id <- genText; probability <- Gen.oneOf(Gen.const(0.0), Gen.const(1.0), Gen.choose(0.0, 1.0))
    title <- Gen.option(genText); year <- Gen.option(Gen.oneOf(Gen.choose(Int.MinValue, Int.MaxValue), Gen.oneOf(0, 1999)))
  } yield ResolverDecision.Fallback(source, id, probability, title, year)

  val genLeaning: Gen[ResolverDecision.Leaning] =
    Gen.zip(genFilm, Gen.oneOf(Gen.choose(Int.MinValue, Int.MaxValue), Gen.oneOf(0, 1))).map { case (film, number) => ResolverDecision.Leaning(film, number) }

  val genMembers: Gen[Seq[ListingKey]] = Gen.choose(1, 4).flatMap(Gen.listOfN(_, genKey))

  /** A trace over some of the members: the rule a node accepted by, its candidate, and the pooled rule. */
  def genTrace(members: Seq[ListingKey]): Gen[DecisionTrace] = for {
    pooled <- Gen.option(genText)
    nodes <- Gen.sequence[Seq[Option[(ListingKey, DecisionTrace.Node)]], Option[(ListingKey, DecisionTrace.Node)]](members.map(key =>
      Gen.option(Gen.zip(genText, Gen.option(genFilm)).map { case (accepted, candidate) => key -> DecisionTrace.Node(Some(accepted), Nil, Nil, candidate = candidate) })))
  } yield DecisionTrace(pooled, None, nodes.flatten.toMap)

  val genDecision: Gen[ResolverDecision] = for {
    members <- genMembers; film <- Gen.option(genFilm)
    confidence <- Gen.oneOf(Gen.const(0.0), Gen.const(1.0), Gen.choose(0.0, 1.0)); basis <- Gen.oneOf(ResolverDecision.Basis.values.toSeq)
    explanation <- genTexts; contradictions <- genTexts; fallback <- Gen.option(genFallback)
    leaning <- Gen.option(genLeaning); candidate <- Gen.option(genLeaning)
    unanswered <- Gen.oneOf(Gen.const(0), Gen.choose(0, Int.MaxValue))
    agreed <- Gen.choose(0, 3).flatMap(Gen.mapOfN(_, Gen.zip(genText, genText)))
    awaits <- Gen.choose(0, 4).flatMap(Gen.listOfN(_, genQuestion)).map(_.toSet)
    filmTitled <- Gen.choose(0, 2).flatMap(Gen.listOfN(_, Gen.oneOf(members))).map(_.toSet)
    trace <- genTrace(members)
  } yield ResolverDecision(members, film, confidence, basis, explanation, contradictions, fallback, leaning, unanswered, agreed, candidate, awaits, filmTitled)(trace)
}
