package services.identity

import models.{Helios, KinoBulgarska, KinoMikro, KinoOaza, KinoPalacowe, Kinoteka, Multikino}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer

import scala.util.Random
import services.identity.vocabulary.{CatalogueId, TitleDecorations}
import services.identity.measures.{Listing, Resolution}

/**
 * A kept listing ([[Listing.kept]], [[ListingRetention]]) never joins a present listing whose feed link the PRESENT
 * sources overrule toward another film than its own, nor keeps that link standing (the owner, 2026-11-01, "B"; DE "Eternity"),
 * on every seed: however many venues the feed links, however many entries credit the other film, whatever the kept
 * listing states, and whichever order the model is told -- the incremental model deciding as a whole resolve does.
 */
class KeptOverruledApartSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  import FilmTable.listing

  private val films  = Eternities.films
  private val Linked = Seq(KinoMikro, KinoOaza, KinoPalacowe, Kinoteka, Helios, Multikino)
  private def fed(l: Listing, source: String, id: String) = l.copy(catalogueIds = Seq(CatalogueId(source, id)))

  private final case class Case(linked: Seq[Listing], others: Seq[Listing], kept: Listing) {
    def all: Seq[Listing] = linked ++ others :+ kept
  }
  private def caseOf(seed: Long): Case = {
    val random  = new Random(seed)
    val linked  = Linked.take(1 + random.nextInt(Linked.size)).map(v =>
      fed(listing(v, "Eternity", Option.when(random.nextBoolean())(2025)), "cineamo", "1259102m"))
    val kept    = ListingRetention.kept(listing(KinoBulgarska, "Eternity", Some(2025),
      Option.when(random.nextBoolean())("David Freyne"), Option.when(random.nextBoolean())(114)).copy(page = Some("https://www.kinoheld.de/film/eternity")))
    Case(linked, Eternities.ofMeures, kept)
  }

  private def whole(listings: Seq[Listing]): Resolution =
    IdentityResolver.resolve(listings, new FilmTable(films, normalizer), normalizer, ResolveInputs.Unpinned)

  "a present listing whose feed link the present sources overrule" should "never take the film a kept listing pulls it to, on every seed" in {
    val wrong = (1L to 32L).flatMap { seed =>
      val c = caseOf(seed)
      val r = whole(c.all)
      c.linked.flatMap(l => Option.when(r.decisionOf(l.key).film.contains(1259102))(s"seed $seed: ${l.venue} took 1259102\n${c.all.map(x => r.decisionOf(x.key).render).distinct.mkString("\n")}"))
    }
    wrong shouldBe empty
  }

  it should "be decided by the incremental model, told in any order, as a whole resolve decides it" in {
    val apart = (1L to 16L).flatMap { seed =>
      val c     = caseOf(seed)
      val model = new IncrementalResolver(new FilmTable(films, normalizer), normalizer, IdentityCalibration.resolver, decorations = TitleDecorations.None)
      new Random(seed).shuffle(c.all).grouped(2).foreach(batch => model.batch(seen = batch))
      val incremental = model.decisions.flatMap(d => d.members.map(_ -> d.film)).toMap
      val r = IdentityResolver.resolve(c.all, new FilmTable(films, normalizer), normalizer,
        ResolveInputs.Unpinned.copy(decorations = TitleDecorations.None))
      c.all.flatMap(l => Option.when(incremental.get(l.key).flatten != r.decisionOf(l.key).film)(s"seed $seed: ${l.venue} ${incremental.get(l.key)} vs ${r.decisionOf(l.key).film}"))
    }
    apart shouldBe empty
  }

  // DE "Lauras Stern", drift seed 33 (2026-12-12): one venue's scrape away, the rival's present sources fell below the
  // overrule and the link stood; the kept listing of the rival counts toward the overrule it held while present, and is
  // not kept apart from the node its link is overruled toward its own film. The gap never serves the linked film (R1).
  private def gapCase(seed: Long): Case = {
    val random = new Random(seed)
    val linked = Linked.take(1 + random.nextInt(Linked.size)).map(v =>
      fed(listing(v, "Eternity", Option.when(random.nextBoolean())(2025)), "cineamo", "1259102m"))
    val (present, away) = if (random.nextBoolean()) (Eternities.ofMeures(0), Eternities.ofMeures(1)) else (Eternities.ofMeures(1), Eternities.ofMeures(0))
    Case(linked, Seq(present), ListingRetention.kept(away))
  }

  "a kept listing of the film a feed link's overrule names" should "keep the link overruled while its venue is away: never the linked film, on every seed" in {
    val wrong = (1L to 32L).flatMap { seed =>
      val c = gapCase(seed)
      val r = whole(c.all)
      c.linked.flatMap(l => Option.when(r.decisionOf(l.key).film.contains(1259102))(s"seed $seed: ${l.venue} took 1259102\n${c.all.map(x => r.decisionOf(x.key).render).distinct.mkString("\n")}"))
    }
    wrong shouldBe empty
  }

  it should "leave the linked listings on the rival the present sources and the kept one back, on every seed" in {
    val moved = (1L to 32L).flatMap { seed =>
      val c = gapCase(seed)
      val r = whole(c.all)
      c.linked.flatMap(l => Option.unless(r.decisionOf(l.key).film.contains(1769681))(s"seed $seed: ${l.venue} took ${r.decisionOf(l.key).film}"))
    }
    moved shouldBe empty
  }
}
