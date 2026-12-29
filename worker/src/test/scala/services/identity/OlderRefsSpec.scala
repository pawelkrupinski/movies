package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{Answer, CandidateQuery, Dependency, Pin, PinClaim, ProseWords, Question}
import services.identity.measures.Listing
import services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments}
import ratchets.testsupport.ThePoint.thePoint

/** A member read by name is its value where the ref's code has it and None where it does not — never a compile error
 *  (the compile into old refs itself: scripts/identity-slice-old-ref-test.sh). */
class OlderRefsSpec extends AnyFlatSpec with Matchers {
  private final case class Billing(title: String, properTitle: Option[String])
  private final class Rules { def peel(title: String): String = title.stripSuffix(" (18)"); val facts: String = "none" }

  "a field read by name" should "be its value where the class has it" in {
    OlderRefs.field(Billing("NT Live: Hamlet", None), "title") shouldBe Some("NT Live: Hamlet")
    OlderRefs.optionalText(Billing("NT Live: Hamlet", Some("National Theatre Live: Hamlet")), "properTitle") shouldBe
      Some("National Theatre Live: Hamlet")
  }

  it should "be None where it holds none or the class has no such field" in {
    OlderRefs.optionalText(Billing("Lalka", None), "properTitle") shouldBe None
    OlderRefs.field(Billing("Lalka", None), "searchTitle") shouldBe None
    OlderRefs.optionalText(Billing("Lalka", None), "title") shouldBe None // not optional text
  }

  "a member called by name" should "be called, with its arguments, where the class has it" in {
    OlderRefs.call(new Rules, "peel", "Obsession (18)") shouldBe Some("Obsession")
    OlderRefs.call(new Rules, "facts") shouldBe Some("none")
  }

  it should "be None where the class has no such member, or none taking that many arguments" in {
    OlderRefs.call(new Rules, "titleFacts", "Lalka") shouldBe None
    OlderRefs.call(new Rules, "peel") shouldBe None
  }

  // A tool's wrapper over the lookups, written in the oldest ref's terms, overrides no lookup a newer ref added: passed by
  // name to its source, the agreement's synopsis evidence reads the recording's overviews through it.
  "a wrapper's lookups" should "pass the members named to its source, and answer the rest itself" in {
    val words  = ProseWords.ofDescription(Seq("Binti meets Elias in Belgium."))
    val source = new IdentityLookups {
      def hasDetail(listing: Listing) = false
      def detail(listing: Listing) = Answer.Known(None)
      def candidates(query: CandidateQuery) = Answer.Known(Nil)
      def film(tmdbId: TmdbId) = Answer.Unknown
      override def overview(tmdbId: TmdbId) = Answer.Known(Some(words))
    }
    val wrapper = new IdentityLookups {
      def hasDetail(listing: Listing) = source.hasDetail(listing)
      def detail(listing: Listing) = source.detail(listing)
      def candidates(query: CandidateQuery) = source.candidates(query)
      def film(tmdbId: TmdbId) = Answer.Known(None)   // its own answer
    }
    wrapper.overview(TmdbId(577285)) shouldBe Answer.Known(None)
    val passing = OlderRefs.passing(classOf[IdentityLookups], wrapper, source, OlderRefs.NewerLookups)
    thePoint {
      passing.overview(TmdbId(577285)) shouldBe Answer.Known(Some(words))
      passing.film(TmdbId(577285)) shouldBe Answer.Known(None)
      // a lookup read again (the stage's and the family index's re-read) reads through the proxy as a direct read does
      IdentityLookups.reread(passing, Dependency.Aspect.Overview, Question.FilmRecord(TmdbId(577285)), _ => None) shouldBe Some(Answer.Known(Some(words)))
      IdentityLookups.reread(passing, Dependency.Aspect.Answer, Question.FilmRecord(TmdbId(577285)), _ => None) shouldBe Some(Answer.Known(None))
    }
  }

  // The wiring object the slice reads its agreement policy from was IdentityProjectionWiring before 2026-11-20, and
  // IdentityCutoverWiring before 2026-10-18: a slice
  // dropped into either kind of ref reaches it by name, and gets the same answers the worker wires.
  "the projection wiring" should "be found under this ref's name and answer as the worker's agreement does" in {
    OlderRefs.projectionWiring shouldBe modules.wiring.AgreementWiring
    OlderRefs.call(OlderRefs.projectionWiring, "identities", "pl") shouldBe Some(modules.wiring.AgreementWiring.identities("pl"))
    OlderRefs.call(OlderRefs.projectionWiring, "listedOn", "de") shouldBe Some(None)
  }

  // The family answers' store takes its feed since 2026-10-24, with no default since 2026-12-25 (Main #4120): the slice
  // builds it by name, in this ref with a feed that announces what is filed, in one from before it with none.
  "the family answers' store, built by name" should "be this ref's own, its filings announced on a feed" in {
    val store = OlderRefs.familyAnswerStore[FamilyAnswerStore](new InMemoryTmdbDocuments, tools.SpecClock.Pinned)
    val query = CandidateQuery.Title("Lalka")
    store.fileSearch(query)
    store.follow(FamilyAnswerStore.Followed(_ => false, _ == Dependency.searchId(query), _ => Set.empty))
    store.fileSearch(query)
    store.version shouldBe 1
  }

  it should "take the documents and the clock alone where the ref's store has no feed" in {
    val store = OlderRefs.familyAnswerStore[OlderRefsSpec.FeedlessStore]("documents", tools.SpecClock.Pinned)
    (store.docs, store.clock) shouldBe (("documents", tools.SpecClock.Pinned))
  }

  "the resolve's inputs, read by name" should "be the ones the worker's builder makes, its pins among them" in {
    val pin = Pin(Seq(models.ListingKey.Published("Kino Muza", "Lalka", None, Nil)), PinClaim.IsFilm(TmdbId(1081010)), "pawel", "a spec",
      java.time.Instant.EPOCH)
    val built = ResolveInputs.of(Seq(pin))
    OlderRefs.resolveInputs(Seq(pin)) shouldBe ((built.calibration, built.pins, built.decorations))
  }

  they should "pass on every input the builder makes: a new one fails here before the slice decides without it" in {
    ResolveInputs.Unpinned.productElementNames.toSet shouldBe OlderRefs.ResolvedInputs
  }
}

object OlderRefsSpec {
  /** The family answers' store as a ref from before 2026-10-24 has it. */
  final class FeedlessStore(val docs: String, val clock: java.time.Clock)
}
