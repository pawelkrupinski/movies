package services.identity.agreement

import scala.concurrent.duration.*

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.Question
import tools.Stopwatch

/** [[InlineAsker]]: which shapes may be asked inline, and the rounds of an inline ask against their count and time. */
class InlineAskerSpec extends AnyFlatSpec with Matchers {
  private val gap = Question.Record(TmdbId(1))
  private val other = Question.Record(TmdbId(2))
  private final class Ticks { var nanos = 1000L }

  private final class Recording(clock: Option[Stopwatch] = None) extends AgreementStage.AskNow {
    var asks: List[(Set[Question], FiniteDuration)] = Nil
    def apply(questions: Set[Question], within: FiniteDuration): Unit = asks = (questions, within) :: asks
    override def timedBy: Option[Stopwatch] = clock
  }
  private val found = Some(StoredVerdict("7", 42L, Map.empty, None))

  "A new asker" should "ask nothing inline until its first pass is over" in {
    val asker = new InlineAsker(new Recording, _ => ())
    asker.firstPass shouldBe true
    asker.mayAsk(5L, None) shouldBe false
    asker.firstPass = false
    asker.mayAsk(5L, None) shouldBe true
  }

  "A shape" should "be asked inline only with an ask wired, no verdict held and no earlier ask of its shape" in {
    val asker = new InlineAsker(new Recording, _ => ())
    asker.firstPass = false
    asker.mayAsk(5L, found) shouldBe false
    asker.asked += 5L
    asker.mayAsk(5L, None) shouldBe false
    asker.mayAsk(6L, None) shouldBe true
    val never = new InlineAsker(AgreementStage.AskNow.Never, _ => ())
    never.firstPass = false
    never.mayAsk(5L, None) shouldBe false
  }

  "The ask that is never wired" should "be untimed and return from any question it is asked" in {
    val never = AgreementStage.AskNow.Never
    never(Set(gap), scala.concurrent.duration.Duration.Zero)
    never.timedBy shouldBe None
  }

  "An inline ask's rounds" should "note the first round's questions as begun, ask each round now, and read what it asked again" in {
    val ticks = new Ticks
    val asks = new Recording(Some(new Stopwatch(() => ticks.nanos)))
    var begun: List[Set[Question]] = Nil
    var refetched: List[Set[Question]] = Nil
    val source = new InlineAsker(asks, q => refetched = q :: refetched).asking(q => begun = q :: begun)
    source.askedInline(0, Set(gap)) shouldBe true
    ticks.nanos += 1500.millis.toNanos
    source.askedInline(1, Set(other)) shouldBe true
    begun shouldBe List(Set(gap))
    refetched shouldBe List(Set(other), Set(gap))
    asks.asks shouldBe List((Set(other), 3500.millis), (Set(gap), 5.seconds))
  }

  "An inline ask's rounds with no stopwatch" should "take no time, bounded by their count alone" in {
    val asks = new Recording
    val source = new InlineAsker(asks, _ => ()).asking(_ => ())
    source.askedInline(0, Set(gap)) shouldBe true
    source.askedInline(3, Set(gap)) shouldBe true
    source.askedInline(4, Set(gap)) shouldBe false
    asks.asks.map(_._2).toSet shouldBe Set(5.seconds)
  }

  "A round" should "be due while something is left to ask, fewer rounds than the limit were made and the time is not spent" in {
    InlineAsker.due(Set(gap), 0, 0L) shouldBe Some(5.seconds)
    InlineAsker.due(Set(gap), 0, 4999L) shouldBe Some(1.milli)
    InlineAsker.due(Set(gap), 0, 5000L) shouldBe None
    InlineAsker.due(Set(gap), 3, 0L) shouldBe Some(5.seconds)
    InlineAsker.due(Set(gap), 4, 0L) shouldBe None
    InlineAsker.due(Set.empty, 0, 0L) shouldBe None
    InlineAsker.Rounds("now", Set(gap), count = 1).due(1000L) shouldBe Some(4.seconds)
  }

  "Rounds read" should "gather what every round asked and count them" in {
    val rounds = InlineAsker.Rounds(1, Set(gap)).read(2, (_, asked) => Set(other) -- asked)
    rounds shouldBe InlineAsker.Rounds(2, Set(other), Set(gap), 1)
    rounds.read(3, (_, asked) => asked) shouldBe InlineAsker.Rounds(3, Set(gap, other), Set(gap, other), 2)
  }

  /** `InlineAsker.decided` over `rounds`, answering each key read by `answers` (every read noted): what it came to, the keys read. */
  private def decide(rounds: InlineAsker.Rounds[Int])(answers: PartialFunction[HeldAnswers.Key[?], Any]): (Int, List[HeldAnswers.Key[?]]) = {
    var read: List[HeldAnswers.Key[?]] = Nil
    val decided = HeldAnswers.decided[HeldAnswers.Key[?], Int] { key => read = key :: read; answers(key) } { held =>
      InlineAsker.decided(held, rounds)(_ => rounds.now + 1, (_, _, _) => Set.empty)._1
    }
    (decided, read.reverse)
  }

  "A decision's first round with nothing to ask" should "still be read of the held answers, which note the shape as asked inline" in {
    val (outcome, read) = decide(InlineAsker.Rounds(0, Set.empty)) { case InlineAsker.Asked(0, _) => false }
    outcome shouldBe 0
    read shouldBe List(InlineAsker.Asked(0, Set.empty))
  }

  "A decision's later round with nothing to ask" should "make no ask, reading nothing" in {
    val (outcome, read) = decide(InlineAsker.Rounds(0, Set.empty, count = 1))(PartialFunction.empty)
    outcome shouldBe 0
    read shouldBe Nil
  }

  "A decision's round with questions to ask" should "be made when its ask was, and then read again" in {
    val (outcome, read) = decide(InlineAsker.Rounds(0, Set(gap))) {
      case InlineAsker.Asked(0, _) => true
      case HeldAnswers.AfterRound(_, _) => false
      case InlineAsker.Asked(1, _) => false
    }
    outcome shouldBe 1
    read.head shouldBe InlineAsker.Asked(0, Set(gap))
  }
}
