package tools

import clients.tools.ScriptedByMethodHttpFetch
import services.identity.vocabulary.{CatalogueQuestion, Question}
import services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files
import java.util.concurrent.atomic.AtomicInteger

/** A catalogue page whose host never answers the capture: Identity capture #24 (run 49242335974), whose uk resolve read
 *  the links of a retired flicks.co.uk page (HTTP 403 on every ask) and failed as "the capture replays wanting catalogue
 *  answers" -- the family questions' give-up ([[AgreementQuestionRounds]]) never covered a catalogue question. */
class CatalogueGiveUpSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private val Refused  = CatalogueQuestion.Page("https://www.flicks.co.uk/movie/royal-ballet-and-opera-2024-25-alices-adventures-in-wonderland/")
  private val Answered = CatalogueQuestion.Page("https://www.flicks.co.uk/movie/answered/")

  private final class Refusing(val asks: AtomicInteger = new AtomicInteger)
      extends ScriptedByMethodHttpFetch(
        url => { asks.incrementAndGet(); throw new HttpStatusException(403, "GET", url, None) },
        (url, _) => throw new HttpStatusException(403, "POST", url, None))

  "A catalogue question whose ask keeps failing" should "be given up as unreachable after the rounds' attempts, and asked no more" in {
    val fetch     = new Refusing
    val catalogue = new CatalogueFill(new FamilyAnswerStore(new InMemoryTmdbDocuments, SpecClock.Pinned, feed = new services.tmdb.FiledAnswerFeed), SpecClock.Pinned, fetch)
    (1 to AgreementQuestionRounds.Attempts).foreach { _ => catalogue.unreachable shouldBe empty; catalogue.file(Set(Refused)) }
    catalogue.unreachable shouldBe Set(Refused)
    val asked = fetch.asks.get
    catalogue.file(Set(Refused))
    fetch.asks.get shouldBe asked
  }

  "An unreachable catalogue question" should "be kept in the fixture, for the replay to leave open and its gaps not to name" in {
    val capture = UnmatchedClusters.Capture(models.Country.all.head, Nil, Nil, Map.empty, Map.empty, Map.empty, Set.empty, Map.empty, Map.empty,
      unreachableCatalogue = Set(Refused))
    val file = tempFile("unmatched", ".json.gz")
    try {
      UnmatchedClusters.write(file, capture)
      val read = UnmatchedClusters.read(file)
      read.unreachableCatalogue shouldBe Set(Refused)
      UnmatchedClusters.catalogueUnasked(read, Set(Question.Catalogue(Refused), Question.Catalogue(Answered))) shouldBe Set(Answered)
    } finally Files.deleteIfExists(file)
  }
}
