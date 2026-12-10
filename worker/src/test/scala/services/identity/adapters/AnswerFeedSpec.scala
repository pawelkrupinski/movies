package services.identity
package adapters

import models.{ImdbId, TmdbId, TmdbPersonId}
import services.identityvenuepages.VenuePageIndex
import services.tmdb.{FamilyAnswerStore, FiledAnswerFeed, InMemoryTmdbDocuments, TmdbKind, TmdbStore, TmdbStoreWrites}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.{AgreementStage, SourceHit}
import services.identity.vocabulary.VoterFamily
import tools.MutableClock

import java.time.Instant
import scala.collection.mutable
import services.identity.vocabulary.{Hit, Question}

/** One feed for every store's filings: the agreement's version and changes, the model's TMDB keys and venue page keys
 *  come out of it as each source announced them on its own before — side by side, filing by filing. */
class AnswerFeedSpec extends AnyFlatSpec with Matchers {

  /** The family store's own change log as it was before the feed (FamilyAnswerStore's `noteFiled`/`changedSince`), fed
   *  the filings that store made: what the agreement's view must answer exactly. */
  private final class FamilyLogBefore(kept: Int) {
    private val filed   = new java.util.concurrent.atomic.AtomicLong()
    private val changes = new java.util.concurrent.ConcurrentSkipListMap[Long, String]()
    def version: Long = filed.get
    def noteFiled(id: String): Unit = { changes.put(filed.incrementAndGet(), id); while (changes.size > kept) changes.pollFirstEntry(); () }
    def changedSince(version: Long): Option[Set[String]] = {
      import scala.jdk.CollectionConverters._
      Option.when(changes.isEmpty || version >= changes.firstKey - 1 || version >= filed.get)(changes.tailMap(version, false).values.asScala.toSet)
    }
  }

  "the agreement's view, the TMDB store's listeners and the venue pages' subscribers" should
    "see every filing as the stores' own announcements did, whatever the feed carries beside them" in {
    val kept     = 7   // small, so the oldest filings are dropped many times over
    val clock    = new MutableClock(Instant.parse("2026-10-24T00:00:00Z"))
    val docs     = new InMemoryTmdbDocuments
    val feed     = new FiledAnswerFeed(kept)
    val tmdb     = new TmdbStore(docs, clock, feed)
    val families = new FamilyAnswerStore(docs, clock, feed)
    val before   = new FamilyLogBefore(kept)

    val tmdbHeard, venueHeard = mutable.ArrayBuffer.empty[String]
    val tmdbExpected, venueExpected = mutable.ArrayBuffer.empty[String]
    tmdb.onChanged(tmdbHeard += _)
    feed.subscribe(key => if (VenuePageIndex.isKey(key)) venueHeard += key)
    val tmdbValues = mutable.Map.empty[String, Seq[Int]]

    val random = new scala.util.Random(20261024L)
    val titles = Seq("Snow Leopard", "Es", "Kuzma", "Renoir")
    (1 to 400).foreach { step =>
      random.nextInt(6) match {
        case 0 => val (family, title) = (VoterFamily.values(random.nextInt(VoterFamily.values.length)), titles(random.nextInt(titles.size)))
                  families.fileTitled(family, title, Seq(SourceHit(s"id$step", title, None, None)))
                  before.noteFiled(FamilyAnswerStore.titleId(family, title))
        case 1 => val id = s"tt${random.nextInt(5)}"
                  families.fileRecord(VoterFamily.Imdb, id, None)
                  before.noteFiled(FamilyAnswerStore.recordId(VoterFamily.Imdb, id))
        case 2 => val film = random.nextInt(5)   // a TMDB record read again, noted by the asker
                  families.noteFiled(AgreementStage.recordReadId(TmdbId(film)))
                  before.noteFiled(AgreementStage.recordReadId(TmdbId(film)))
        case 3 => val (imdbId, ids) = (s"tt${random.nextInt(4)}", Seq(random.nextInt(3) + 1))   // moves only when its films do
                  tmdb.question(TmdbStore.findId(ImdbId(imdbId)), ids.map(id => Hit(TmdbId(id), s"film $id", None, Some(2000), 1.0)))
                  if (!tmdbValues.get(imdbId).contains(ids)) { tmdbValues(imdbId) = ids; tmdbExpected += TmdbStore.keyOf(TmdbKind.Query, TmdbStore.findId(ImdbId(imdbId))) }
        case 4 => val key = VenuePageIndex.keyOf("kinoteka", s"https://kinoteka.pl/film/${random.nextInt(4)}|$step")
                  feed.publish(key)   // what the worker's VenuePageIndex `changed` does at a settle
                  venueExpected += key
        case _ => tmdb.person(TmdbPersonId(random.nextInt(3) + 100), Nil, Nil)   // a person's credits: filed once, then unmoved
      }
      withClue(s"after filing $step: ") {
        families.version shouldBe before.version
        (0L to before.version).foreach(v => families.changedSince(v) shouldBe before.changedSince(v))
      }
    }
    tmdbHeard.forall(TmdbStore.isKey) shouldBe true   // the family answers and venue pages on the feed reach no TMDB listener
    tmdbHeard.filter(_.startsWith(s"${TmdbKind.Query.collection}:")) shouldBe tmdbExpected
    tmdbHeard.count(_.startsWith(s"${TmdbKind.Person.collection}:")) shouldBe 3
    venueHeard shouldBe venueExpected
    before.version should be > kept.toLong   // the drop of the oldest was met
  }

  "the agreement's view" should "count a TMDB find or record the stage waits on, as the question it waits on — and no other" in {
    val clock    = new MutableClock(Instant.parse("2026-10-24T00:00:00Z"))
    val docs     = new InMemoryTmdbDocuments
    val feed     = new FiledAnswerFeed
    val tmdb     = new TmdbStore(docs, clock, feed)
    val families = new FamilyAnswerStore(docs, clock, feed)
    val awaited  = mutable.Set[Question](Question.Find(ImdbId("tt2")), Question.Record(TmdbId(7)))
    families.follow(FamilyAnswerStore.Followed(awaited.contains, _ => false, _ => Set.empty))
    def film(id: TmdbId, year: Int): Unit = TmdbStoreWrites.film(tmdb, id.value, year)
    // a take-up's filings: finds and records none waits on move nothing
    (1 to 50).foreach { id =>
      tmdb.question(TmdbStore.findId(ImdbId(s"tt1$id")), Seq(Hit(TmdbId(id + 200), s"film $id", None, Some(2000), 1.0)))
      film(TmdbId(id + 100), 2000)
    }
    families.version shouldBe 0
    // the find and the record it waits on, under the ids its questions are asked by
    tmdb.question(TmdbStore.findId(ImdbId("tt2")), Nil)
    film(TmdbId(7), 2026)
    families.version shouldBe 2
    families.changedSince(0) shouldBe Some(Set(Question.Find(ImdbId("tt2")).id.get, AgreementStage.recordReadId(TmdbId(7))))
    // filed again unmoved, nothing; once no longer waited on, a move counts no more
    tmdb.question(TmdbStore.findId(ImdbId("tt2")), Nil)
    awaited.clear()
    film(TmdbId(7), 2025)
    families.version shouldBe 2
  }

  // the no-drift principle (docs/design/identity-no-drift.md): a verdict is a cache of everything it read, so a filing of
  // anything one read — a TMDB record, a search (below) — must reach the stage, waited on or not (DE "Dolly": the record
  // of the film TMDB leaned to, filed after the verdict, never reopened it)
  it should "count a TMDB record a kept verdict read, as its receipt names it, waited on or not" in {
    val clock    = new MutableClock(Instant.parse("2026-10-24T00:00:00Z"))
    val docs     = new InMemoryTmdbDocuments
    val feed     = new FiledAnswerFeed
    val tmdb     = new TmdbStore(docs, clock, feed)
    val families = new FamilyAnswerStore(docs, clock, feed)
    val read     = mutable.Set[String](AgreementStage.recordReadId(TmdbId(7)))
    families.follow(FamilyAnswerStore.Followed(_ => false, read.contains, _ => Set.empty))
    def film(id: TmdbId, year: Int): Unit = TmdbStoreWrites.film(tmdb, id.value, year)
    film(TmdbId(8), 2000)
    tmdb.question(TmdbStore.titleSearchId("pl", "lalka"), Seq(Hit(TmdbId(9), "Lalka", None, Some(1968), 1.0)))
    families.version shouldBe 0   // neither read: nothing moves
    film(TmdbId(7), 2026)
    families.changedSince(0) shouldBe Some(Set(AgreementStage.recordReadId(TmdbId(7))))
    tmdb.question(TmdbStore.findId(ImdbId("tt3")), Nil)   // a find is the agreement's own question: counted only as one
    families.version shouldBe 1
  }

  "a view" should "count only the keys it accepts, each view on its own" in {
    val feed   = new FiledAnswerFeed
    val agreed = feed.view(services.identity.agreement.AnswerFeed.agreementKeys(_).toList)
    val all    = feed.view(Seq(_))
    Seq(TmdbStore.keyOf(TmdbKind.Query, TmdbStore.findId(ImdbId("tt1"))), VenuePageIndex.keyOf("g", "p"), "imdb|title|Es", "find|tt1")
      .foreach(feed.publish)
    agreed.version shouldBe 2
    agreed.changedSince(0) shouldBe Some(Set("imdb|title|Es", "find|tt1"))
    all.version shouldBe 4
  }

  it should "count a filing under every key it names, one version each" in {
    val feed  = new FiledAnswerFeed
    val named = feed.view(key => if (key == "both") Seq("a", "b") else Nil)
    Seq("none", "both").foreach(feed.publish)
    named.version shouldBe 2
    named.changedSince(0) shouldBe Some(Set("a", "b"))
    named.changedSince(1) shouldBe Some(Set("b"))
  }

  // docs/design/search-filing-ids.md: each search filed by its own id, through the stage's index of what it read
  "a search's filing" should "come as that search's own id, through its root or a hit's film, while a verdict reads it, and never as another's" in {
    import services.identity.vocabulary.{CandidateQuery, Dependency, ObservationReads}
    val clock    = new MutableClock(Instant.parse("2026-10-24T00:00:00Z"))
    val docs     = new InMemoryTmdbDocuments
    val feed     = new FiledAnswerFeed
    val tmdb     = new TmdbStore(docs, clock, feed)
    val families = new FamilyAnswerStore(docs, clock, feed)
    val reads    = new ObservationReads
    val index    = new services.identity.agreement.SearchFilings(reads, _ => (), families.fileSearch)
    val (lalka, akira) = (CandidateQuery.Title("lalka"), CandidateQuery.Title("akira"))
    val read     = mutable.Set[String](Dependency.searchId(lalka))
    families.follow(FamilyAnswerStore.Followed(_ => false, read.contains, index.searchesReading))
    def film(id: TmdbId, year: Int): Unit = TmdbStoreWrites.film(tmdb, id.value, year, Some("Lalka"))
    tmdb.question(TmdbStore.titleSearchId("pl", "lalka"), Seq(Hit(TmdbId(9), "Lalka", None, Some(1968), 1.0)))
    tmdb.question(TmdbStore.titleSearchId("pl", "akira"), Seq(Hit(TmdbId(10), "Akira", None, Some(1988), 1.0)))
    film(TmdbId(9), 1968); film(TmdbId(10), 1988)
    val asked = new services.lookupfill.StoredTmdbLookups(tmdb, "pl", UnansweredTmdbLookups, reads)
    Seq(lalka, akira).foreach(asked.candidates)
    val before = families.version
    // the hit's film: no record any verdict reads, yet it moves what the search answers (the hole of 2.2; prod
    // 2026-12-01/02: five receipts whose person or hit moved stood unread until another search was filed)
    film(TmdbId(9), 1969)
    families.changedSince(before) shouldBe Some(Set(Dependency.searchId(lalka)))
    val unread = families.version
    film(TmdbId(10), 1989)  // a search no verdict reads: nothing moves
    tmdb.question(TmdbStore.titleSearchId("pl", "akira"), Seq(Hit(TmdbId(10), "Akira", None, Some(1989), 1.0)))
    families.version shouldBe unread
    // its root filed: its own id alone, which re-reads no receipt naming only another search
    tmdb.question(TmdbStore.titleSearchId("pl", "lalka"), Seq(Hit(TmdbId(9), "Lalka", None, Some(1969), 1.0), Hit(TmdbId(11), "Lalka", None, Some(2026), 1.0)))
    (families.version, families.changedSince(unread)) shouldBe ((unread + 1, Some(Set(Dependency.searchId(lalka)))))
    // a search filed itself (a restart's stored receipt's): as its own id, the model hearing nothing
    val heard = mutable.ArrayBuffer.empty[String]
    tmdb.onChanged(heard += _)
    families.fileSearch(lalka)
    (families.changedSince(unread + 1), heard.toSeq) shouldBe ((Some(Set(Dependency.searchId(lalka))), Nil))
    families.fileSearch(akira)   // none reads it
    families.version shouldBe unread + 2
  }
}
