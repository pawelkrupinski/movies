package services.identity

import models.{ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.FamilyClosure.Edge
import services.identity.KnownCasePins.*
import services.evidence.ListingConstraints
import services.identity.vocabulary.{Pin, PinClaim, PinConstraints}
import services.identity.vocabulary.FamilyClosure
import ratchets.testsupport.ThePoint.thePoint
/**
 * Pins as HARD constraints: what the resolver reads from the pin set through
 * `PinConstraints`.
 */
class PinConstraintsSpec extends AnyFlatSpec with Matchers {

  private val pins = PinConstraints(KnownCasePins.all)
  private val stranger = ListingKey.Published("Kino Amok", "Samson i Dalila", None, Nil)

  "a same-film pin" should "must-link every pinned listing, from the group's smallest key" in {
    val edges = pins.mustLinks.filter(e => lalka.contains(e.a))
    edges.map(e => Set(e.a, e.b)).toSet shouldBe lalka.sorted.tail.map(k => Set(lalka.min, k)).toSet
    edges.foreach { e => e.must shouldBe true; e.reason shouldBe ListingConstraints.MustLink.Pinned.toString }
  }

  it should "give its listings one block key, so the family closure keeps them in one family" in {
    val keys = lalka.map(k => k -> pins.blockKeys(k)).toMap
    val family = FamilyClosure.families(keys)
    lalka.map(family).distinct should have size 1
    FamilyClosure.crossings(family, pins.mustLinks.filter(e => lalka.contains(e.a))) shouldBe empty
  }

  it should "override a derived cannot-link inside the group, and nothing outside it" in {
    val derived = Edge(mockingjay2015, mockingjay2026, must = false, reason = "different bracketed years")
    pins.admits(derived) shouldBe false
    pins.admits(derived.copy(b = stranger)) shouldBe true
  }

  "a film pin" should "decide the listing's film over whatever its own lookup answered" in {
    pins.filmOf(opetanie) shouldBe Some(TmdbId(Possession1981))
    pins.filmOf(stranger) shouldBe None
    pins.blockKeys(opetanie) should contain(s"id:$Possession1981")
  }

  "a never-film pin" should "drop the denied answer, and cannot-link the listing from every listing that is that film" in {
    pins.deniedFilms(metSamson) should contain(DeMilleSamson)
    val filmOf = Map[ListingKey, TmdbId](stranger -> TmdbId(DeMilleSamson))
    thePoint {
      pins.cannotLinks(Seq(metSamson, stranger, opetanie), filmOf.get) shouldBe
        Seq(Edge(metSamson, stranger, must = false, reason = ListingConstraints.CannotLink.PinnedNotFilm.toString))
      // Sharing the denied film's block key keeps that cannot-link inside one family.
      pins.blockKeys(metSamson) should contain(s"id:$DeMilleSamson")
    }
  }

  it should "refuse a derived must-link onto the denied film" in {
    val onto = PinConstraints(KnownCasePins.all :+
      Pin(Seq(stranger), PinClaim.IsFilm(TmdbId(DeMilleSamson)), "fixture", "the bare listing is the 1949 film", At))
    onto.admits(Edge(metSamson, stranger, must = true, reason = "same title")) shouldBe false
    onto.admits(Edge(opetanie, stranger, must = true, reason = "same title")) shouldBe false // two pinned films
  }

  "the pin set" should "report pins that contradict each other, and no conflict for the fixture" in {
    pins.conflicts shouldBe empty
    val contradicting = PinConstraints(KnownCasePins.all ++ Seq(
      Pin(Seq(opetanie), PinClaim.NeverFilm(TmdbId(Possession1981)), "fixture", "changed my mind", At),
      Pin(Seq(lalka.head), PinClaim.IsFilm(TmdbId(1)), "fixture", "a", At),
      Pin(Seq(lalka.last), PinClaim.IsFilm(TmdbId(2)), "fixture", "b", At)))
    thePoint {
      contradicting.conflicts should have size 2
    }
  }

  it should "be a function of the pin SET, not its order" in {
    PinConstraints(KnownCasePins.all.reverse).mustLinks shouldBe pins.mustLinks
    PinConstraints(KnownCasePins.all.reverse).blockKeys(lalka.last) shouldBe pins.blockKeys(lalka.last)
  }

  "a pin's id" should "be its content: the same claim on the same listings is the same pin" in {
    Pin(lalka.reverse, PinClaim.SameFilm, "someone else", "other words", At.plusSeconds(60)).id shouldBe lalkaPin.id
    Pin(lalka, PinClaim.IsFilm(TmdbId(1)), "fixture", "x", At).id should not be lalkaPin.id
  }

  "the pins touching listings" should "be named by their ids, whichever of their listings is asked" in {
    val one = Pin(Seq(stranger, lalka.head), PinClaim.SameFilm, "fixture", "one film", At)
    val two = Pin(Seq(opetanie), PinClaim.NeverFilm(TmdbId(1)), "fixture", "never", At)
    val set = PinConstraints(Seq(one, two))
    set.idsTouching(Set(lalka.head)) shouldBe Set(one.id)
    set.idsTouching(Set(opetanie, stranger)) shouldBe Set(one.id, two.id)
    set.idsTouching(Set(lalka.last)) shouldBe empty
  }

  "a group pinned to two films" should "name no film, and the same film asserted twice names it once" in {
    val two   = PinConstraints(Seq(
      Pin(Seq(stranger), PinClaim.IsFilm(TmdbId(1)), "fixture", "a", At), Pin(Seq(stranger), PinClaim.IsFilm(TmdbId(2)), "fixture", "b", At)))
    val twice = PinConstraints(Seq(
      Pin(Seq(stranger), PinClaim.IsFilm(TmdbId(1)), "fixture", "a", At), Pin(Seq(stranger), PinClaim.IsFilm(TmdbId(1)), "fixture", "again", At)))
    two.filmOf(stranger) shouldBe None
    twice.filmOf(stranger) shouldBe Some(TmdbId(1))
    twice.mustLinks shouldBe empty
  }
}
