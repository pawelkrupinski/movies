package services.identity

import models.TmdbId
import java.util.concurrent.atomic.AtomicReference
import services.identity.measures.Film
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.concurrent.ConcurrentLinkedQueue
import scala.jdk.CollectionConverters.*
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, ObservationReads, Question}
import ratchets.testsupport.ThePoint.thePoint

/** The model's lookups counted and timed: a round is the source's own, whole (its batching and its filing: the batch
 *  adapter's, StoredFirstLookups / StoredTmdbLookups, TmdbStoreSpec and LiveAsksSpec), nothing is held for the asks
 *  after it -- a model batch's answers are its `BatchAnswers`' (BatchAnswersSpec) -- and a released question is
 *  forgotten. */
class TrackedLookupsSpec extends AnyFlatSpec with Matchers {

  /** A store: every question reads the key `q:<sortKey>`, named as its own as the batch adapter's store names it, and
   *  answers what `answers` says now. */
  private class Store(reads: ObservationReads) extends PagelessLookups {
    val answers = new AtomicReference[Map[CandidateQuery, Seq[Hit]]](Map.empty)
    val asked   = new ConcurrentLinkedQueue[CandidateQuery]()
    def candidates(query: CandidateQuery): Answer[Seq[Hit]] = {
      asked.add(query)
      reads.reading(Question.Candidate(query))("q:" + query.sortKey)
      Answer.Known(answers.get.getOrElse(query, Nil))
    }
    def film(id: TmdbId): Answer[Option[Film]] = Answer.Known(None)
  }

  private val queries = (1 to 20).map(i => CandidateQuery.Title(s"Film $i"))
  private def searched(lookups: IdentityLookups, asked: Seq[CandidateQuery]) = lookups.fetch(AnswerSource.Questions(searches = asked)).searches

  "a fetch" should "be the source's round, each question asked once and every one answered" in {
    val reads  = new ObservationReads
    val store  = new Store(reads)
    store.answers.set(queries.zipWithIndex.map { case (q, i) => q -> Seq(Hit(TmdbId(i), s"Film $i", None, None, 1)) }.toMap)
    val lookups = new TrackedLookups(store, reads)
    searched(lookups, queries) shouldBe queries.map(q => q -> Answer.Known(store.answers.get()(q))).toMap
    store.asked.asScala.toSeq.sortBy(_.sortKey) shouldBe queries.sortBy(_.sortKey)   // each once
  }

  "a released question" should "leave nothing behind in the reads index" in {
    val reads   = new ObservationReads
    val lookups = new TrackedLookups(new Store(reads), reads)
    searched(lookups, queries)
    reads.keys shouldBe queries.size
    lookups.released(queries, Nil, Nil)
    thePoint {
      reads.keys shouldBe 0
    }
  }

  "a fetch" should "hold nothing for a later ask: an answer filed since is read" in {
    val reads   = new ObservationReads
    val store   = new Store(reads)
    val lookups = new TrackedLookups(store, reads)
    val query   = queries.head
    searched(lookups, Seq(query))
    store.answers.set(Map(query -> Seq(Hit(TmdbId(9), "Film 1", None, Some(2026), 5))))   // the fill filed a new answer
    lookups.candidates(query) shouldBe Answer.Known(Seq(Hit(TmdbId(9), "Film 1", None, Some(2026), 5)))
  }

  "the read report" should "name the questions read in rounds and one by one" in {
    val reads   = new ObservationReads
    val lookups = new TrackedLookups(new Store(reads), reads)
    searched(lookups, queries)
    lookups.fetch(AnswerSource.Questions(records = Seq(TmdbId(1), TmdbId(2), TmdbId(3))))
    lookups.candidates(queries.head)
    lookups.render should (startWith ("reads: 23 fetched in ") and include ("1 one by one in "))
  }

  // TrackedLookups forwarded the trait by hand and dropped the release day and how the source numbers its films: the
  // trait's defaults stood in, a day read off the record and TMDB numbering, whatever the wrapped source said.
  "the tracked lookups" should "answer every question it does not track as the source it wraps does" in {
    val reads = new ObservationReads
    val day   = java.time.LocalDate.of(2026, 12, 8)
    val source = new Store(reads) {
      override def releaseDay(tmdbId: TmdbId): Answer[Option[java.time.LocalDate]] = if tmdbId == TmdbId(7) then Answer.Known(Some(day)) else Answer.Unknown
      override def numbersFilmsByTmdbId: Boolean = false
    }
    val lookups = new TrackedLookups(source, reads)
    lookups.releaseDay(TmdbId(7)) shouldBe Answer.Known(Some(day))
    lookups.releaseDay(TmdbId(8)) shouldBe Answer.Unknown
    lookups.numbersFilmsByTmdbId shouldBe false
    thePoint { new Store(reads).numbersFilmsByTmdbId shouldBe true }                // a source that says nothing numbers its films by TMDB's ids
  }

  "a batch" should "count each page, search and record read through it, as an ask, and time them one by one" in {
    val reads   = new ObservationReads
    val lookups = new TrackedLookups(new Store(reads), reads, new BatchReads())
    lookups.inBatch { counted =>
      counted.detail(FilmTable.listing(models.KinoMuza, "Lalka")) shouldBe Answer.Known(None)
      counted.candidates(queries.head) shouldBe Answer.Known(Nil)
      counted.film(TmdbId(1)) shouldBe Answer.Known(None)
    }
    lookups.lastBatchReads.asks shouldBe 3L
    lookups.render should include("3 one by one")
  }
}

object TrackedLookupsSpec {
  /** Wait until `condition` holds -- a state another thread reaches, never a time -- failing past a bound no healthy run
   *  nears (a hang would otherwise hold the suite forever). */
  def until(condition: => Boolean): Unit = {
    var polls = 0
    while !condition && polls < 200000 do { java.util.concurrent.locks.LockSupport.parkNanos(50000L); polls += 1 }
    assert(condition, "the other thread never reached the state waited for")
  }
}
