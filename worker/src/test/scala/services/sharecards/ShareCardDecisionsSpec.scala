package services.sharecards

import models.CardId

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.OptionValues
import org.scalatest.matchers.should.Matchers

import ShareCardBackfill.Trigger
import ShareCardMetrics.{CityOutcome, Outcome}
import ShareCardDrawing.Step
import models.TaskFinished
import services.readmodel.ShareCardRef
import services.tasks.HandlerOutcome
import models.TaskType
import tools.ThePoint.thePoint

/** The pure decisions of the share-card package, each away from the effects it used to be mixed with. */
class ShareCardDecisionsSpec extends AnyFlatSpec with Matchers with OptionValues {
  private def inputs(id: String = "a") = ShareCardInputs(CardId(id), "pl", id, None, Nil, Seq("p"), None, None, None, None, None, None, "h")

  "A render's plan" should "keep a card that exists, retry the poster of a posterless one only in the retry mode" in {
    import RenderMode.*
    thePoint {
      ShareCardDrawing.plan(ShareCardDrawing.Card.Posterless("v"), Ordinary) shouldBe ShareCardDrawing.Plan(Nil, (Outcome.Existing, Some("v")))
      ShareCardDrawing.plan(ShareCardDrawing.Card.OnPoster("v"), PosterRetry).steps shouldBe Nil
      ShareCardDrawing.plan(ShareCardDrawing.Card.Posterless("v"), PosterRetry) shouldBe
        ShareCardDrawing.Plan(List(Step.Poster(PosterAttempt.Retry) -> Outcome.Rendered), (Outcome.Existing, Some("v")))
    }
  }

  it should "draw a missing card on its poster then without one, or whole when the film lists no poster" in {
    thePoint {
      ShareCardDrawing.plan(ShareCardDrawing.Card.Undrawn, RenderMode.Ordinary) shouldBe ShareCardDrawing.Plan(
        List(Step.Poster(PosterAttempt.First) -> Outcome.Rendered, Step.Whole -> Outcome.RenderedNoPoster), (Outcome.Failed, None))
      ShareCardDrawing.plan(ShareCardDrawing.Card.UndrawnWithoutPoster, RenderMode.FirstCard) shouldBe
        ShareCardDrawing.Plan(List(Step.Whole -> Outcome.Rendered), (Outcome.Failed, None))
    }
  }

  "A render task's outcome" should "reschedule a failed card until its attempts run out, skip a superseded one" in {
    thePoint {
      RenderShareCardWork.outcomeOf(Outcome.Failed, 1, 3) shouldBe a[HandlerOutcome.Reschedule]
      RenderShareCardWork.outcomeOf(Outcome.Failed, 3, 3) shouldBe HandlerOutcome.Done
      RenderShareCardWork.outcomeOf(Outcome.Superseded, 1, 3) shouldBe HandlerOutcome.Skipped
      RenderShareCardWork.outcomeOf(Outcome.Rendered, 1, 3) shouldBe HandlerOutcome.Done
    }
  }

  "A city render task's outcome" should "reschedule a failure within its attempts, skip a city it was not given" in {
    thePoint {
      RenderCityCardWork.outcomeOf(Some(CityOutcome.Failed), 2, 3) shouldBe a[HandlerOutcome.Reschedule]
      RenderCityCardWork.outcomeOf(Some(CityOutcome.Failed), 3, 3) shouldBe HandlerOutcome.Done
      RenderCityCardWork.outcomeOf(Some(CityOutcome.Refused), 1, 3) shouldBe HandlerOutcome.Done
      RenderCityCardWork.outcomeOf(None, 1, 3) shouldBe HandlerOutcome.Skipped
    }
  }

  "A city card that threw" should "end refused for want of room, failed otherwise, and be warned about only then" in {
    val city = models.City.all.head
    thePoint {
      CityCardWriter.failure(new NoRoomForShareCard("city", "full")) shouldBe CityOutcome.Refused
      CityCardWriter.failure(new java.io.IOException("disk")) shouldBe CityOutcome.Failed
      CityCardWriter.complaint(city, new NoRoomForShareCard("city", "full")) shouldBe None
      CityCardWriter.complaint(city, new java.io.IOException("disk")).value should include("could not be drawn: IOException: disk")
    }
  }

  "A city card drawn" should "be unchanged when the stored card is its version, rendered otherwise" in {
    thePoint {
      CityCardWriter.outcome(Some("abc"), "abc") shouldBe CityOutcome.Unchanged
      CityCardWriter.outcome(Some("old"), "abc") shouldBe CityOutcome.Rendered
      CityCardWriter.outcome(None, "abc") shouldBe CityOutcome.Rendered
    }
  }

  "A finished render's follow-up" should "re-project when the card is the render's own, release a first card's hold otherwise" in {
    val in      = inputs()
    val current = in.version(None)
    thePoint {
      ShareCardFollowUp.after(Some(current), in, RenderMode.Ordinary, superseded = fail("asked")) shouldBe ShareCardFollowUp.Next.Refresh
      ShareCardFollowUp.after(None, in, RenderMode.FirstCard, superseded = false) shouldBe ShareCardFollowUp.Next.ReleaseHold
      ShareCardFollowUp.after(None, in, RenderMode.FirstCard, superseded = true) shouldBe ShareCardFollowUp.Next.Nothing
      ShareCardFollowUp.after(Some("other"), in, RenderMode.Ordinary, superseded = fail("asked")) shouldBe ShareCardFollowUp.Next.Nothing
    }
  }

  "The backfill's trigger" should "read a prune's mode and a render's film, and ignore other events" in {
    thePoint {
      ShareCardBackfill.trigger(TaskFinished(TaskType.PruneShareCards, "t", Map(PruneShareCardsWork.ModeKey -> PruneShareCardsWork.Budget))) shouldBe
        Some(Trigger.Prune(PruneMode.Budget))
      ShareCardBackfill.trigger(TaskFinished(TaskType.PruneShareCards, "t", Map.empty)) shouldBe Some(Trigger.Prune(PruneMode.Daily))
      ShareCardBackfill.trigger(TaskFinished(TaskType.RenderShareCard, "t", Map.empty)) shouldBe None
    }
  }

  "The poster cache" should "name the candidate whose key the file carries, and count a load only when it went to the origin" in {
    thePoint {
      ShareCardPosters.cachedUrl(Some(ShareCardPosters.key("u2")), Seq("u1", "u2")) shouldBe Some("u2")
      ShareCardPosters.cachedUrl(Some("x"), Seq("u1")) shouldBe None
      ShareCardPosters.cachedUrl(None, Seq("u1")) shouldBe None
      ShareCardPosters.loadResult(hit = true, anyCandidate = true, loaded = true) shouldBe PosterLoadResult.NotAttempted
      ShareCardPosters.loadResult(hit = false, anyCandidate = false, loaded = false) shouldBe PosterLoadResult.NotAttempted
      ShareCardPosters.loadResult(hit = false, anyCandidate = true, loaded = false) shouldBe PosterLoadResult.Failed
      ShareCardPosters.loadResult(hit = false, anyCandidate = true, loaded = true) shouldBe PosterLoadResult.Succeeded
    }
  }

  "The first working rendition" should "stop at the first success, else give the last reason" in {
    var pulled = 0
    def attempts(results: Either[String, Int]*) = results.iterator.map { r => pulled += 1; r }
    thePoint {
      ShareCardPosters.firstWorking(attempts(Left("a"), Right(2), Right(3))) shouldBe Right(2)
      pulled shouldBe 2
      ShareCardPosters.firstWorking(attempts(Left("a"), Left("b"))) shouldBe Left("b")
      ShareCardPosters.firstWorking(Iterator.empty[Either[String, Int]]) shouldBe Left(PosterFailure.DecodeError)
    }
  }

  "The live films" should "be complete only when both reads answered, tokens those on screen" in {
    val refs = Seq(ShareCardRef(CardId("a"), Some("v")), ShareCardRef(CardId("b"), None))
    val films = LiveShareCards.films(Some(refs), Some(LiveShareCards.withCards(refs)))
    thePoint {
      films.screened shouldBe Set(CardId("a"))
      films.complete shouldBe true
      films.tokens shouldBe Set(ShareCardFile.token(CardId("a")))
      LiveShareCards.films(Some(refs), None).complete shouldBe false
      LiveShareCards.films(None, Some(Set(CardId("a")))) shouldBe LiveShareCards.Films(Seq.empty, Set(CardId("a")), complete = false, tokens = Set.empty)
    }
  }
}
