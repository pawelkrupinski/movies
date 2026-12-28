package services.identity

import models.TmdbId
import services.identity.measures.{Candidate, Film}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{Answer, Hit}

/**
 * A recorded film's base candidate is its record. The corpus holds both — `records` and `base` — for every film,
 * and a copy made to restate the popularity the record already carries was a second Film per film: 30k shells on
 * worker-uk's corpus (heap dump 2026-10-07).
 */
class CandidateOfSpec extends AnyFlatSpec with Matchers {
  private val hits = Seq(Hit(TmdbId(7), "Samson et Dalila", None, Some(2026), 12.0), Hit(TmdbId(7), "Samson et Dalila", None, Some(2026), 30.0))

  "a candidate of a record carrying its popularity" should "be the record itself" in {
    val record = Film("Samson et Dalila", year = Some(2026), popularity = Some(4.0))
    (Candidate.of(TmdbId(7), hits, Answer.Known(Some(record))).film eq record) shouldBe true
  }

  "a candidate of a record carrying none" should "take its hits' highest popularity" in {
    val record = Film("Samson et Dalila", year = Some(2026))
    Candidate.of(TmdbId(7), hits, Answer.Known(Some(record))).film shouldBe record.copy(popularity = Some(30.0))
  }

  "a candidate of no record" should "be built from its most popular hit" in {
    Candidate.of(TmdbId(7), hits, Answer.Known(None)).film shouldBe Film("Samson et Dalila", None, Nil, Some(2026), popularity = Some(30.0))
  }

  "a candidate whose record is not answered yet" should "be built from its hits, and await its record" in {
    val awaiting = Candidate.of(TmdbId(7), hits, Answer.Unknown)
    awaiting.film shouldBe Film("Samson et Dalila", None, Nil, Some(2026), popularity = Some(30.0))
    awaiting.awaitingRecord shouldBe true
    Candidate.of(TmdbId(7), hits, Answer.Known(None)).awaitingRecord shouldBe false
  }

  "a candidate of no record and no hit" should "be a film of no title, nothing else stated" in {
    Candidate.of(TmdbId(7), Nil, Answer.Failed).film shouldBe Film("", None, Nil, None, popularity = None)
  }
}
