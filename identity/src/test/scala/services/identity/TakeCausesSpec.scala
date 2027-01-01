package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import models.{CinemaShowing, FilmId, Imdb, ListingKey, Multikino, MovieRecord, SourceData, StoredMovieRecord, TmdbId}
import services.identity.measures.ResolverDecision

/** The causes no listing's leaving decides (the projection's spec holds those): what set the projection off, whether the
 *  store holds this process's takes, and whether a decision took another film. */
class TakeCausesSpec extends AnyFlatSpec with Matchers {

  private val pionier: ListingKey =
    ListingKey.Published("Kino Pionier 1907", "Kupiłem motocykl, który jest wampirem", Some(1990), Seq("Dirk Campbell"))
  private val lost  = TakeChange(pionier, Some(FilmId("film-41153")), Some(TmdbId(41153)), None)
  private val prior = Some(TakeChange.Prior(ResolverDecision.Basis.OwnMatch, 0.9, None))
  private def reading(trigger: String = "periodic", ownTakes: Boolean = true,
                      republished: Option[ListingKey => Boolean] = Some(_ => false),
                      stored: FilmId => Option[StoredMovieRecord] = _ => None,
                      published: ListingKey => Boolean = _ => true, publishedAt: ((String, String)) => Boolean = _ => true) =
    TakeCauses.Reading(stored, published, publishedAt, republished, _ => Seq(pionier), trigger, ownTakes)

  "a take's cause" should "be the code's while the store holds another build's takes, whatever set the projection off" in {
    TakeCauses.of(lost, reading("deploy", ownTakes = false)) shouldBe Some(TakeChange.Cause.Code)
    TakeCauses.of(lost, reading("answer", ownTakes = false, republished = None)) shouldBe Some(TakeChange.Cause.Code)
  }

  it should "be the evidence's when an answer filed or a stored film moved set the projection off, or a listing it stood on was re-published" in {
    TakeCauses.of(lost.copy(prior = prior), reading("answer+scrape")) shouldBe Some(TakeChange.Cause.Evidence)
    TakeCauses.of(lost.copy(prior = prior), reading("film-change")) shouldBe Some(TakeChange.Cause.Evidence)
    TakeCauses.of(lost.copy(prior = prior), reading(ownTakes = false, republished = Some(Set(pionier)))) shouldBe Some(TakeChange.Cause.Evidence)
  }

  it should "be the code's for this build's decision replaced on the same inputs, regrouped when no decision took another film" in {
    TakeCauses.of(lost.copy(prior = prior), reading("scrape")) shouldBe Some(TakeChange.Cause.Code)
    TakeCauses.of(lost, reading("scrape")) shouldBe Some(TakeChange.Cause.Regrouped)
  }

  // the stored film the listing left held its venue slot (Multikino's "lalka") and an IMDb slot, which no venue publishes
  private val slot   = SourceData(title = Some("Lalka"), rawTitle = Some("Lalka"), releaseYear = Some(2026), director = Seq("Kowalski"))
  private val held   = StoredMovieRecord("Lalka", Some(2026), MovieRecord(data = Map(CinemaShowing(Multikino, "lalka") -> slot, Imdb -> slot)), FilmId("film-41153"))
  private val slotAt = (Multikino.displayName, "lalka")
  private val heldKey = ListingKey.ofSource(CinemaShowing(Multikino, "lalka"), slot).getOrElse(fail("a venue slot keys a listing"))

  it should "be the evidence's when a venue slot the stored film held is no longer published, under the slot and under its listing" in {
    def cause(published: ListingKey => Boolean, publishedAt: ((String, String)) => Boolean) =
      TakeCauses.of(lost, reading(stored = _ => Some(held), published = published, publishedAt = publishedAt))
    cause(_ => false, _ => false) shouldBe Some(TakeChange.Cause.Evidence)
    cause(_ => false, _ == slotAt) shouldBe Some(TakeChange.Cause.Regrouped)   // the slot is still there, its listing's key gone
    cause(_ == heldKey, _ => false) shouldBe Some(TakeChange.Cause.Regrouped)  // the listing is published under another slot
  }

  it should "not count a slot no venue publishes as left" in {
    val imdbOnly = held.copy(record = MovieRecord(data = Map(Imdb -> slot)))
    TakeCauses.of(lost, reading(stored = _ => Some(imdbOnly), published = _ => false, publishedAt = _ => false)) shouldBe Some(TakeChange.Cause.Regrouped)
  }

  it should "name no cause for a new listing's first take" in {
    TakeCauses.of(TakeChange(pionier, None, None, Some(TmdbId(41153))), reading()) shouldBe None
  }
}
