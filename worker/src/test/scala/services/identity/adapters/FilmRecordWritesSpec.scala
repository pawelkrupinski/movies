package services.identity
package adapters

import models.ImdbId
import services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, TmdbKind, TmdbStore}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.SourceRecord
import services.identity.vocabulary.{Answer, VoterFamily}

/** Every store that keeps a film's record writes it in the ONE format ([[IdentityAnswerBson]]) and reads it back with
 *  every fact: a family's record answer, IMDb's record of a title (the agreed film: AgreementVerdictsSpec). */
class FilmRecordWritesSpec extends AnyFlatSpec with Matchers {
  private val roots = measures.RootsFilm.record

  "a family's record answer" should "be filed in the one format and read back with every fact" in {
    val docs  = new InMemoryTmdbDocuments
    val store = new FamilyAnswerStore(docs, tools.SpecClock.Pinned, feed = new services.tmdb.FiledAnswerFeed)
    val found = SourceRecord(roots, Map("imdb" -> "tt0047395"))
    store.fileRecord(VoterFamily.Wiki, "Q7366720", Some(found))
    store.answers(VoterFamily.Wiki).record("Q7366720") shouldBe Answer.Known(Some(found))
    store.document(FamilyAnswerStore.recordId(VoterFamily.Wiki, "Q7366720")).map(_.get("record")) shouldBe Some(IdentityAnswerBson.film(Some(roots)))
  }

  "IMDb's record of a title" should "be filed in the one format and read back with every fact, none as null" in {
    val docs  = new InMemoryTmdbDocuments
    val store = new TmdbStore(docs, tools.SpecClock.Pinned, feed = new services.tmdb.FiledAnswerFeed)
    val id    = TmdbStore.imdbRecordId(ImdbId("tt0047395"))
    store.imdbRecord(id, Some(roots))
    val record = docs.get(TmdbKind.Query, Seq(id)).get(id).map(_.get("record"))
    record shouldBe Some(IdentityAnswerBson.film(Some(roots)))
    record.flatMap(IdentityAnswerBson.filmOf) shouldBe Some(roots)
    store.imdbRecord(id, None)
    docs.get(TmdbKind.Query, Seq(id)).get(id).map(_.get("record")).flatMap(IdentityAnswerBson.filmOf) shouldBe None
  }
}
