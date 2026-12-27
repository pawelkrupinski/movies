package services.identity

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Film, ListingShape, MeasuredListing}
import services.identity.vocabulary.ListingDating
import services.titles.billing.Credits.AuthorCredit

/** The edges of the listing-shape predicates: the seasons and lengths at which a rule stops, and the cases with several
 *  titles, pieces or quotes where only one of them decides. */
class ListingShapeEdgesSpec extends AnyFlatSpec with Matchers {
  import FilmTable.listing

  "a credit that denies a film" should "need the film's year two seasons before the screenings, its work as a title, none carrying the author, and another director" in {
    val credit = AuthorCredit("Fallen Angels", "Noël Coward")
    def film(year: Option[Int] = Some(1995), titles: Seq[String] = Nil, directors: Option[Seq[String]] = Some(Seq("Wong Kar-wai"))) =
      Film("Fallen Angels", year = year, alternativeTitles = titles, directors = directors)
    ListingShape.creditDenies(credit, film(), Some(2026)) shouldBe true
    ListingShape.creditDenies(credit, film(year = Some(2024)), Some(2026)) shouldBe true
    ListingShape.creditDenies(credit, film(year = Some(2025)), Some(2026)) shouldBe false
    ListingShape.creditDenies(credit, film(year = None), Some(2026)) shouldBe false
    ListingShape.creditDenies(credit, film(), None) shouldBe false
    ListingShape.creditDenies(credit, film(titles = Seq("Noël Coward's Fallen Angels")), Some(2026)) shouldBe false
    ListingShape.creditDenies(credit, film(directors = None), Some(2026)) shouldBe false
    ListingShape.creditDenies(credit, film(directors = Some(Nil)), Some(2026)) shouldBe false
    ListingShape.creditDenies(credit, film(directors = Some(Seq("Noël Coward"))), Some(2026)) shouldBe false
    ListingShape.creditDenies(AuthorCredit("Other Work", "Noël Coward"), film(), Some(2026)) shouldBe false
  }

  "a silent billing" should "be read in any of the title's spellings" in {
    ListingShape.billsASilentFilm(listing(KinoMuza, "Nosferatu - silent film")) shouldBe true
    ListingShape.billsASilentFilm(listing(KinoMuza, "Nosferatu").copy(title = "Nosferatu", rawTitle = "Nosferatu - Stummfilm mit Livemusik")) shouldBe true
    ListingShape.billsASilentFilm(listing(KinoMuza, "Nosferatu")) shouldBe false
  }

  "a staged show's own record" should "be titled as a show where the billing names one, in a word that is not the venue's" in {
    val film = Film("Cbeebies Panto: Treasure Island")
    ListingShape.showsOwnRecord("CBeebies Panto: Treasure Island", film) shouldBe true
    ListingShape.showsOwnRecord("CBeebies Panto: Treasure Island", Film("Treasure Island")) shouldBe false
    ListingShape.showsOwnRecord("Treasure Island", film) shouldBe false
    ListingShape.showsOwnRecord("CBeebies Panto: Treasure Island", film, _ == "panto") shouldBe false
    ListingShape.showsOwnRecord("CBeebies Panto: Treasure Island", film, _ == "island") shouldBe true
  }

  "a relay by what names a broadcast" should "be a concert film's place, a stage work or a named broadcast, never the bare word live" in {
    ListingShape.relaysNamed(listing(KinoMuza, "Hauser symfonicznie z Royal Albert Hall"), "hauser symfonicznie z royal albert hall") shouldBe true
    ListingShape.relaysNamed(listing(KinoMuza, "NT Live: Hamlet"), "nt live: hamlet") shouldBe true
    ListingShape.relaysNamed(listing(KinoMuza, "Jan Logemann LIVE: Show"), "jan logemann live: show") shouldBe false
  }

  "a bill of several works" should "be read from a marker, a set, several quotes or two whole works, each alone" in {
    ListingShape.billsSeveral(listing(KinoMuza, "MOBILE SUIT GUNDAM HATHAWAY DOUBLE BILL")) shouldBe true
    ListingShape.billsSeveral(listing(KinoMuza, "Film A + Film B")) shouldBe true
    ListingShape.billsSeveral(listing(KinoMuza, "Lalka")) shouldBe false
    ListingShape.billsSeveralBeside(listing(KinoMuza, "MOBILE SUIT GUNDAM HATHAWAY DOUBLE BILL"), Film("Gundam")) shouldBe true
    ListingShape.billsSeveralBeside(listing(KinoMuza, "Film A + Film B"), Film("Film A")) shouldBe true
    ListingShape.billsSeveralBeside(listing(KinoMuza, "Lalka"), Film("Lalka")) shouldBe false
    ListingShape.billsSeveral(listing(KinoMuza, "„Lalka” i „Dolly”")) shouldBe true
  }

  "a piece billed beside the film" should "be none with no film, a silent billing, or a quote naming one of the films" in {
    val femme = listing(KinoMuza, "Femme - Frauen heilen die Welt")
    ListingShape.billedBeside(femme, Seq(Film("Femme"))) should not be empty
    ListingShape.billedBeside(femme, Nil) shouldBe None
    ListingShape.billedBeside(listing(KinoMuza, "Stummfilm: Femme - Frauen heilen die Welt"), Seq(Film("Femme"))) shouldBe None
    ListingShape.billedBeside(listing(KinoMuza, "Festiwal Korelacje: „Zemsta” z autorską narracją Artura Andrusa"), Seq(Film("Zemsta"))) shouldBe None
    ListingShape.billedBeside(listing(KinoMuza, "Festiwal Korelacje: „Zemsta” i „Wesele”"), Seq(Film("Zemsta"))) shouldBe None
    ListingShape.billedBeside(listing(KinoMuza, "Femme - „Frauen heilen die Welt”"), Seq(Film("Femme"))) should not be None
  }

  "a title after a piece" should "be the dash's second piece" in {
    ListingShape.titledAfterPiece("LÍDA BAAROVÁ – DOOMED BEAUTY", Film("Doomed Beauty")) shouldBe true
    ListingShape.titledAfterPiece("LÍDA BAAROVÁ – DOOMED BEAUTY", Film("Lída Baarová")) shouldBe false
  }

  "a festival's catalogue namesake" should "be a film ten seasons older, no sooner, undated or the season unknown" in {
    def billed(season: Option[Int] = Some(2026)) = MeasuredListing("Cyberfuck", Some("Pornfilmfestival: Cyberfuck"), dating = ListingDating(screeningsSeason = season))
    ListingShape.festivalsCatalogueNamesake(billed(), Film("Cyberfuck", year = Some(2016))) shouldBe true
    ListingShape.festivalsCatalogueNamesake(billed(), Film("Cyberfuck", year = Some(2017))) shouldBe false
    ListingShape.festivalsCatalogueNamesake(billed(), Film("Cyberfuck", year = None)) shouldBe false
    ListingShape.festivalsCatalogueNamesake(billed(None), Film("Cyberfuck", year = Some(1990))) shouldBe false
  }

  "a bare festival billing" should "name no film whose director's name of five letters or more the billing carries" in {
    def billed(title: String) = MeasuredListing(title, Some(s"Pornfilmfestival: $title"), dating = ListingDating(screeningsSeason = Some(2026)))
    def bare(title: String, director: String) = ListingShape.festivalsBareBilling(billed(title), Film("Qqqq", directors = Some(Seq(director))))
    bare("Hommage Adams Qwerty", "Adams Zzz") shouldBe false
    bare("Hommage Abcd Qwerty", "Abcd Zzz") shouldBe true
    bare("Hommage Adams", "Adams") shouldBe false
    bare("Hommage Longer", "Longer Zzz") shouldBe false
  }

  "an older namesake" should "be older than a newer film, never the same year, undated or in a billing that is no bare one" in {
    val listingBill = MeasuredListing("The Dating Game", Some("Pornfilmfestival: The Dating Game"), dating = ListingDating(screeningsSeason = Some(2026)))
    ListingShape.festivalsOlderNamesake(listingBill, Film("A", year = Some(2024)), Film("B", year = Some(2025))) shouldBe true
    ListingShape.festivalsOlderNamesake(listingBill, Film("A", year = Some(2025)), Film("B", year = Some(2025))) shouldBe false
    ListingShape.festivalsOlderNamesake(listingBill, Film("A", year = None), Film("B", year = Some(2025))) shouldBe false
  }
}
