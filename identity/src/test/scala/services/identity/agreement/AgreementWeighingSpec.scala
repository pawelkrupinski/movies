package services.identity.agreement

import models.{Cinema, Helios, ImdbId, KinoMuza, Multikino, Rialto, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CatalogueId, CatalogueSources, Question, VoterFamily}

import scala.collection.mutable

/** The families' evidence weighed ([[Agreement.weighed]]) over listings and records that differ at the one fact a guard
 *  reads: what corroborates the film, what dissents from it, and which of several listings or takers the guards read. */
class AgreementWeighingSpec extends AnyFlatSpec with Matchers {
  import Agreement.{Catalogue, Venues}

  private def film(title: String, year: Option[Int], directors: Seq[String] = Nil, original: Option[String] = None): Film =
    Film(title, original, Nil, year, None, Option.when(directors.nonEmpty)(directors), None, None)
  private val klondike = SourceRecord(film("Klondike", Some(2022), Seq("Maryna Er Gorbach")))
  private val Takers   = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb)
  private def took(record: SourceRecord, families: Seq[VoterFamily] = Takers): Seq[FamilyVerdict] =
    families.map(family => FamilyTook(FamilyPick(family, "1", record)))
  private def billed(title: String, venue: Cinema = KinoMuza): Listing = FilmTable.listing(venue, title)
  private def agreed(listings: Seq[Listing], verdicts: Seq[FamilyVerdict], thisYear: Option[Int] = None, modelVote: Option[SourceRecord] = None) =
    Agreement.agreed(listings, verdicts, modelVote, thisYear)
  private def corroboratedBy(listings: Seq[Listing], record: SourceRecord, thisYear: Option[Int]): Option[Set[String]] =
    agreed(listings, took(record), thisYear).map(_.corroborated)
  private def atVenues(count: Int): Seq[Listing] = Seq[Cinema](KinoMuza, Multikino, Rialto, Helios).take(count).map(billed("Klondike", _))

  "Every listing of the cluster" should "name the film for it to be weighed" in {
    agreed(Seq(billed("Klondike"), billed("Gold Rush")), took(klondike)) shouldBe None
    agreed(Seq(billed("Klondike"), billed("Klondike: the film")), took(klondike)).map(_.record) shouldBe Some(klondike)
  }

  "A listing's catalogue id naming the families' film" should "corroborate it as the family that holds it names it" in {
    val id     = (family: VoterFamily) => CatalogueId(family.database, "880000")
    val picked = took(klondike).map(verdict => verdict.copy(pick = verdict.pick.map(_.copy(id = "880000"))))
    def catalogued(listings: Listing*) = agreed(listings, picked).map(_.corroborated.contains(Catalogue))
    catalogued(billed("Klondike").copy(catalogueIds = Seq(id(VoterFamily.Imdb)))) shouldBe Some(true)
    // one of the listings carries it
    catalogued(billed("Klondike"), billed("Klondike").copy(catalogueIds = Seq(id(VoterFamily.Imdb)))) shouldBe Some(true)
    // the id of another family's database, though it spells alike
    catalogued(billed("Klondike").copy(catalogueIds = Seq(CatalogueId("elsewhere", "880000")))) shouldBe Some(false)
    catalogued(billed("Klondike").copy(catalogueIds = Seq(CatalogueId(VoterFamily.Imdb.database, "1")))) shouldBe Some(false)
  }

  "A film billed at venues" should "be corroborated by three venues at least, for a record of this year or last" in {
    val released = (year: Option[Int]) => SourceRecord(film("Klondike", year))
    corroboratedBy(atVenues(3), released(Some(2026)), Some(2026)).map(_(Venues)) shouldBe Some(true)
    corroboratedBy(atVenues(4), released(Some(2026)), Some(2026)).map(_(Venues)) shouldBe Some(true)
    corroboratedBy(atVenues(3), released(Some(2025)), Some(2026)).map(_(Venues)) shouldBe Some(true)
    corroboratedBy(atVenues(3), released(Some(2024)), Some(2026)).map(_(Venues)) shouldBe Some(false)
    corroboratedBy(atVenues(2), released(Some(2026)), Some(2026)).map(_(Venues)) shouldBe Some(false)
    corroboratedBy(atVenues(3), released(Some(2026)), None).map(_(Venues)) shouldBe Some(false)
    corroboratedBy(atVenues(3), released(None), Some(2026)).map(_(Venues)) shouldBe Some(false)
  }

  "A lean to another film whose original title is the billed one" should "not complete an agreement of two the film's own lean completes" in {
    val imago     = SourceRecord(film("Imago", Some(2023), Seq("Chajdas")))
    val other     = SourceRecord(film("Other", Some(1986), original = Some("Imago")))
    val completed = took(imago, Seq(VoterFamily.Imdb, VoterFamily.Wiki)) :+ FamilyVerdict(VoterFamily.Filmweb, None, Seq(imago), leaning = Some(imago))
    agreed(Seq(billed("Imago")), completed).map(_.record) shouldBe Some(imago)
    // another film the billed title is the original title of, which a family weighed and leans to
    agreed(Seq(billed("Imago")), completed :+ FamilyVerdict(VoterFamily.RottenTomatoes, None, Seq(other), leaning = Some(other))) shouldBe None
  }

  "A takers' record a listing contradicts" should "refuse the film, whichever of the records it is" in {
    val records = Seq(2021, 2022).map(year => SourceRecord(film("Klondike", Some(year))))
    val takers  = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb).zip(Seq(records(0), records(1), records(0))).map { case (family, record) =>
      FamilyTook(FamilyPick(family, "1", record)) }
    agreed(Seq(FilmTable.listing(KinoMuza, "Klondike", year = Some(2021))), takers).isDefined shouldBe true
    agreed(Seq(FilmTable.listing(KinoMuza, "Klondike", year = Some(2020))), takers) shouldBe None
    // a feed's own claim is one dissent, which three takers do not outweigh
    val feed = billed("Klondike").copy(year = Some(2020), catalogueIds = Seq(CatalogueId(CatalogueSources.Webedia.source, "51988")))
    agreed(Seq(feed), takers) shouldBe None
    agreed(Seq(feed.copy(year = Some(2021))), takers).isDefined shouldBe true
  }

  "The agreed film's record" should "be its first taker's in family order, the others' ids joining it" in {
    val records = Seq(2021, 2022, 2022).map(year => SourceRecord(film("Klondike", Some(year), Nil), Map("imdb" -> s"tt$year")))
    val takers  = Takers.zip(records).map { case (family, record) => FamilyTook(FamilyPick(family, "1", record)) }
    agreed(Seq(billed("Klondike")), takers.reverse).map(_.record.film.year) shouldBe Some(Some(2021))
    agreed(Seq(billed("Klondike")), takers.reverse).flatMap(_.crossId("imdb")) shouldBe Some("tt2021")
  }

  "A listing billing several works" should "refuse the film wherever it is billed among the listings" in {
    agreed(Seq(billed("Klondike"), billed("Klondike + Pan Tadeusz")), took(klondike)) shouldBe None
    agreed(Seq(billed("Klondike"), billed("Klondike")), took(klondike)).isDefined shouldBe true
  }

  "A stage work's namesake" should "be agreed as a screen adaptation only where no listing bills a house" in {
    val mother = SourceRecord(film("mother!", Some(2017), Seq("Darren Aronofsky")), Map("tmdb" -> "381283"))
    val voters = Seq(FamilyTook(FamilyPick(VoterFamily.Wiki, "Q1", mother)), FamilyVerdict(VoterFamily.Metacritic, None, Seq(mother), leaning = Some(mother)))
    agreed(Seq(billed("MOTHER!")), voters, modelVote = Some(mother)).isDefined shouldBe true
    agreed(Seq(billed("MOTHER!"), billed("OPERA-MOTHER!")), voters, modelVote = Some(mother)) shouldBe None
  }

  "TMDB's find of an IMDb id" should "be noted only while it is not answered" in {
    val finding = mutable.Set.empty[Question]
    Agreement.tmdbFound(_ => Answer.Known(Some(TmdbId(1))), ImdbId("tt1"), finding, _ => false) shouldBe Answer.Known(Some(TmdbId(1)))
    finding shouldBe empty
    Agreement.tmdbFound(_ => Answer.Unknown, ImdbId("tt1"), finding, _ => false) shouldBe Answer.Unknown
    finding.toSet shouldBe Set(Question.Find(ImdbId("tt1")))
  }

  "A TMDB-keyed feed's copied original title" should "name no film but the one it links, where the takers' records are another TMDB film" in {
    val smother = SourceRecord(film("Smother", Some(2008), Seq("Vince Di Meglio")), Map("tmdb" -> "16699"))
    val cineamo = billed("Heimsuchung").copy(originalTitle = Some("Smother"), catalogueIds = Seq(CatalogueId(CatalogueSources.Cineamo, "1089789m")))
    agreed(Seq(cineamo), took(smother)) shouldBe None
    // the linked film is the takers': its copy names it
    agreed(Seq(cineamo), took(SourceRecord(smother.film, Map("tmdb" -> "1089789")))).isDefined shouldBe true
    // no TMDB id among the takers' records: the copy is nothing's pull
    agreed(Seq(cineamo), took(SourceRecord(smother.film))).isDefined shouldBe true
    // a feed linking no TMDB film, or no feed at all, copies no TMDB film's title
    val webedia = cineamo.copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Webedia.source, "51988")))
    agreed(Seq(webedia), took(smother)).isDefined shouldBe true
    agreed(Seq(cineamo.copy(catalogueIds = Nil)), took(smother)).isDefined shouldBe true
  }
}
