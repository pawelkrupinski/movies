package services.identity.agreement

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{VenueNames, VoterFamily}

/** Which films a listing's billing names ([[Agreement.namesIt]]), whose own title it is ([[Agreement.anothersOwnTitle]]),
 *  whose director it credits ([[Agreement.billsAnothersDirector]]) and when a family's lean is an edition of the film
 *  ([[Agreement.turnsDown]]): over films and billings that differ at the one word a guard reads. */
class AgreementNamesSpec extends AnyFlatSpec with Matchers {
  private def film(title: String, year: Option[Int] = None, director: Option[String] = None, original: Option[String] = None, alternatives: Seq[String] = Nil): Film =
    Film(title, original, alternatives, year, None, director.map(Seq(_)), None, None)
  private def record(film: Film, ids: Map[String, String] = Map.empty): SourceRecord = SourceRecord(film, ids)
  private def billing(title: String): Listing = FilmTable.listing(KinoMuza, title)

  "A listing's title" should "name a film by the words its normalised title keeps, not by what its search form drops after a plus" in {
    // an event bolted on after the head, searched as the head alone: the film the event's word names is none the billing names
    val bolted = billing("xyz+Moulin PREMIERA").copy(cleanTitle = "xyz+Moulin", title = "xyz+Moulin", searchTitle = Some("abc"))
    Agreement.namesIt(bolted, Seq(film("Premiera"))) shouldBe false
    Agreement.namesIt(bolted.copy(searchTitle = Some("xyz")), Seq(film("Premiera"))) shouldBe false
    // a decoration the clean title drops names no film, though one word of the film's title is the title's own
    val decorated = billing("Le Moulin PREMIERA").copy(cleanTitle = "Le Moulin", title = "Le Moulin")
    Agreement.namesIt(decorated, Seq(film("Premiera"))) shouldBe false
    Agreement.namesIt(decorated, Seq(film("Moulin Premiera"))) shouldBe true
  }

  it should "name a film by its title without a leading article of two words at least, by any one of its titles" in {
    val billed = billing("Camp der Verlorenen")
    Agreement.namesIt(billed, Seq(film("Das Camp der Verlorenen", alternatives = Seq("Zorro Zorro")))) shouldBe true
    Agreement.namesIt(billed, Seq(film("Zorro Zorro"))) shouldBe false
    Agreement.namesIt(billing("Black Phone"), Seq(film("The Black Phone"))) shouldBe true
    Agreement.namesIt(billing("Phone"), Seq(film("The Phone"))) shouldBe false
  }

  it should "name a film piece by piece, each piece of the title a run of the billed one's words of four letters at least, one of them whole" in {
    val billed = billing("Paddington Bear: Winter Warmers")
    Agreement.namesIt(billed, Seq(film("Paddington: Winter Warmers", alternatives = Seq("Zorro Zorro")))) shouldBe true
    Agreement.namesIt(billing("Dune Prophecy: Winter Warmers"), Seq(film("Dune: Winter Warmers"))) shouldBe true
    Agreement.namesIt(billing("Paddington Bear: Winter Warmers: Extra Cut"), Seq(film("Paddington: Winter Warmers: Extra Cut"))) shouldBe true
    Agreement.namesIt(billing("It Follows: Chapter Two"), Seq(film("It: Chapter Two"))) shouldBe false
    // no piece whole: no title the billing names piece by piece
    Agreement.namesIt(billing("Alpha Beta: Gamma Delta"), Seq(film("Alpha: Gamma"))) shouldBe false
  }

  "A listing billing the original title of another film" should "be that film's own, whichever of the records is the film" in {
    val (first, second) = (record(film("Imago A"), Map("imdb" -> "ttA")), record(film("Imago B"), Map("imdb" -> "ttB")))
    val namesake        = record(film("Other", original = Some("Imago")), Map("imdb" -> "ttZ"))
    val ofFirst         = record(film("Zzz", original = Some("Imago")), Map("imdb" -> "ttA"))
    def own(weighed: SourceRecord*) = Agreement.anothersOwnTitle(Seq(billing("Imago")), Seq(first, second), Seq(FamilyVerdict(VoterFamily.Imdb, None, weighed)))
    own(namesake) shouldBe true
    // a record of the film itself, filed under the billed original title: the film's own, though the other record is another entry
    own(ofFirst, namesake) shouldBe false
  }

  "A listing billing another film's director" should "be refused only where no record of the film is credited by the billing" in {
    val segan     = record(film("Blood Relatives", Some(2022), Some("Noah Segan")), Map("imdb" -> "ttS"))
    val chabrol   = record(film("Blood Relatives", Some(1978), Some("Claude Chabrol")))
    val banner    = billing("Hitchcock & Chabrol: Blood Relatives")
    def bills(listings: Seq[Listing], records: Seq[SourceRecord], weighed: SourceRecord*) =
      Agreement.billsAnothersDirector(listings, records, Seq(FamilyVerdict(VoterFamily.Wiki, None, weighed)))
    bills(Seq(banner), Seq(segan), chabrol) shouldBe true
    // the namesake is the film itself under another record's id
    bills(Seq(banner), Seq(segan, segan.copy(crossIds = Map("imdb" -> "ttS2"))), chabrol.copy(crossIds = Map("imdb" -> "ttS"))) shouldBe false
    // one listing billing the director is enough
    bills(Seq(billing("Blood Relatives"), banner), Seq(segan), chabrol) shouldBe true
    // a title of the namesake carrying the surname is no credit by the billing
    bills(Seq(banner), Seq(segan), chabrol.copy(film = chabrol.film.copy(alternativeTitles = Seq("Chabrol Relatives")))) shouldBe false
    // one record credited by the billing is the film's
    bills(Seq(banner), Seq(segan, record(film("Blood Relatives", Some(2022), Some("Claude Chabrol")))), chabrol) shouldBe false
  }

  it should "be refused only where no record's director is named whole by the venue's own text" in {
    val segan   = record(film("Blood Relatives", Some(2022), Some("Noah Segan")))
    val named   = record(film("Blood Relatives", Some(2022), Some("Claude Chabrol")))
    val chabrol = record(film("Blood Relatives", Some(1978), Some("Claude Chabrol")))
    val synopsis = billing("Blood Relatives").copy(names = VenueNames.of(Seq("Directed by Claude Chabrol.")))
    def bills(records: SourceRecord*) = Agreement.billsAnothersDirector(Seq(synopsis), records, Seq(FamilyVerdict(VoterFamily.Wiki, None, Seq(chabrol))))
    bills(segan) shouldBe true
    bills(segan, named) shouldBe false
  }

  "A feed's copied original title" should "be a search hit's only where the feed copied one" in {
    Agreement.copiesItsSearchHit(billing("Ganes")) shouldBe false
    Agreement.copiesItsSearchHit(billing("Ganes").copy(originalTitle = Some("Ganges"))) shouldBe false
  }

  "A family's lean" should "be an edition of the film where the work's title is carried by the edition's, no earlier than the work" in {
    val director = Some("Ken Russell")
    val work     = (title: String, year: Option[Int]) => record(film(title, year, director))
    def edition(title: String, year: Option[Int]) = record(film(title, year, director))
    def turnedDown(of: SourceRecord, lean: SourceRecord, records: Seq[SourceRecord] = Nil) =
      Agreement.turnsDown(FamilyVerdict(VoterFamily.Imdb, None, Seq(of), leaning = Some(lean)), Nil, if records.isEmpty then Seq(of) else records, _ == of)
    val devils = work("The Devils", Some(1971))
    val cut    = "Ken Russell's The Devils: The Director's Cut"
    turnedDown(devils, edition(cut, Some(2002))) shouldBe false
    turnedDown(devils, edition(cut, Some(1970))) shouldBe true
    turnedDown(devils, edition(cut, Some(1971))) shouldBe false
    turnedDown(work("The Devils", None), edition(cut, Some(2002))) shouldBe false
    turnedDown(devils, edition(cut, None)) shouldBe false
    // one of the work's titles carried is enough, and one record of the film it is an edition of
    turnedDown(record(film("The Devils", Some(1971), director, alternatives = Seq("Les Diables"))), edition(cut, Some(2002))) shouldBe false
    turnedDown(devils, edition(cut, Some(2002)), Seq(devils, record(film("Other Film", Some(1971), Some("Someone Else"))))) shouldBe false
  }

  it should "need a title of four letters at least, of words, to be carried" in {
    val director = Some("Ken Russell")
    def turnedDown(workTitle: String, editionTitle: String) = Agreement.turnsDown(
      FamilyVerdict(VoterFamily.Imdb, None, Seq(record(film(workTitle, None, director))), leaning = Some(record(film(editionTitle, None, director)))),
      Nil, Seq(record(film(workTitle, None, director))), _.film.title == workTitle)
    turnedDown("Cats", "Cats: Director's Cut") shouldBe false
    turnedDown("Up", "Up: Director's Cut") shouldBe true
    turnedDown("....", "Director's Cut") shouldBe true
  }
}
