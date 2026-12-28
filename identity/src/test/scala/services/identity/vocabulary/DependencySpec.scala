package services.identity.vocabulary

import models.{ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.Dependency.{Answer, Asked, Attempted, Aspect, Lookup, Unparsed, Via, Year}

/** A receipt's dependencies, named and told apart by the one codec the stored receipts use. */
class DependencySpec extends AnyFlatSpec with Matchers {
  private val family: Question.Family = Question.Family(VoterFamily.Imdb, "title|Lalka")
  private val page    = ListingKey.Native("helios", "p1", "Lalka")
  private val search  = CandidateQuery.Title("lalka")
  private val record  = Question.FilmRecord(TmdbId(913760))
  private val venuePage = Lookup(Via.Venues, Aspect.Answer, Question.VenuePage(page))
  private val searched  = Lookup(Via.Tmdb, Aspect.Answer, Question.Candidate(search))

  "a dependency" should "parse back from its encoding, whatever it reads" in {
    val all = Seq(Answer(family), Attempted(Question.Record(TmdbId(7))), Asked(Question.Find(models.ImdbId("tt1"))), Year, venuePage, searched,
      Lookup(Via.Tmdb, Aspect.Answer, record), Lookup(Via.Tmdb, Aspect.Release, record), Lookup(Via.Tmdb, Aspect.Cast, record),
      Lookup(Via.Tmdb, Aspect.Overview, record))
    all.map(dependency => Dependency.parse(Dependency.encode(dependency))) shouldBe all
    Dependency.encode(venuePage) shouldBe s"venues|detail|${ListingKey.serialised(page)}"
    Dependency.encode(Lookup(Via.Tmdb, Aspect.Cast, record)) shouldBe "tmdb|cast|913760"
    Dependency.encode(Lookup(Via.Tmdb, Aspect.Answer, Question.Person(models.TmdbPersonId(5)))) shouldBe "tmdb|?|?"
  }

  it should "keep an id it has no dependency for as Unparsed, which encodes to itself" in {
    for id <- Seq("tried|nonsense", "asked|nonsense", "tmdb|detail|not-a-key", "tmdb|candidates|no-kind", "tmdb|film|abc", "tmdb|bogus|1", "nothing") do
      Dependency.parse(id) shouldBe Unparsed(id)
    Dependency.encode(Unparsed("nothing")) shouldBe "nothing"
  }

  it should "name the search an id carries, and no other" in {
    Dependency.searchOf(Dependency.searchId(search)) shouldBe Some(search)
    Dependency.searchOf(Dependency.encode(Lookup(Via.Tmdb, Aspect.Cast, record))) shouldBe None
    Dependency.searchOf("clock") shouldBe None
  }

  it should "be filed under its question's id, a record's, a search's, or its own encoding, and label its kind for a log line" in {
    Answer(family).filing shouldBe Question.familyId(VoterFamily.Imdb, "title|Lalka")
    Asked(Question.Record(TmdbId(7))).filing shouldBe Question.recordId(TmdbId(7))
    Asked(Question.VenuePage(page)).filing shouldBe "asked|?"
    Lookup(Via.Tmdb, Aspect.Cast, record).filing shouldBe Question.recordId(TmdbId(913760))
    searched.filing shouldBe Dependency.searchId(search)
    Year.filing shouldBe "clock"
    searched.kindLabel shouldBe "lookup-tmdb-Answer-Candidate"
    venuePage.kindLabel shouldBe "lookup-venues-Answer-VenuePage"
    Year.kindLabel shouldBe "Year"
  }

  it should "read a question where it reads an answer, an attempt or a lookup, and TMDB where it reads a record or a search" in {
    Answer(family).readQuestion shouldBe Some(family)
    Attempted(record).readQuestion shouldBe Some(record)
    venuePage.readQuestion shouldBe Some(Question.VenuePage(page))
    Asked(record).readQuestion shouldBe None
    Year.readQuestion shouldBe None
    Seq(searched, Lookup(Via.Tmdb, Aspect.Release, record)).map(_.readsTmdb) shouldBe Seq(true, true)
    Seq(venuePage, Year, Answer(family)).map(_.readsTmdb) shouldBe Seq(false, false, false)
  }

  "a query id" should "swap its kind's NUL for a colon and back, and leave a key with no NUL alone" in {
    Dependency.queryId(search) shouldBe "t:lalka"
    Dependency.queryOf("t:lalka") shouldBe Some(search)
    Dependency.queryOf("no kind") shouldBe None
  }
}
