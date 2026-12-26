package services.identity.agreement

import models.{Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.FilmTable
import services.identity.measures.{Evidence, Film, Listing, MeasuredListing}
import services.identity.vocabulary.{Answer, ScreeningDays}

import java.time.LocalDate

/** The broadcast date join read directly ([[Broadcast.take]], [[Broadcast.superseded]]), over records and listings built by
 *  hand: every reading of a billing, a day and a record that decides which production a cluster screens. */
class BroadcastSpec extends AnyFlatSpec with Matchers {
  private val measured: Listing => MeasuredListing = Evidence.of(_, None).measured

  private def day(text: String) = LocalDate.parse(text)
  private def record(id: Int, title: String, released: Option[String], year: Option[Int] = Some(2026), alternatives: Seq[String] = Nil,
                     directors: Option[Seq[String]] = None): (TmdbId, Film) =
    TmdbId(id) -> Film(title, alternativeTitles = alternatives, year = year, directors = directors, released = released.map(day))
  private def listing(title: String, days: String*): Listing =
    FilmTable.listing(Multikino, title).copy(screenings = ScreeningDays.of(days.map(day)))

  private val samson   = record(1, "The Metropolitan Opera 2026/27: Samson et Dalila", Some("2026-12-05"))
  private val macbeth  = record(2, "The Metropolitan Opera 2026/27: Macbeth", Some("2026-10-17"))
  private val fanciulla = record(3, "The Metropolitan Opera 2026/27: La Fanciulla del West", Some("2027-01-23"))
  private val onTheDay = "2026-12-05"

  private def takeOf(listings: Seq[Listing], records: Seq[(TmdbId, Film)], measure: Listing => MeasuredListing = measured) =
    Broadcast.take(listings, measure, records)()
  private def taken(listings: Seq[Listing], records: Seq[(TmdbId, Film)]): Option[TmdbId] =
    takeOf(listings, records).toOption.flatten.map(_.film)

  "a cluster's days" should "count as screened when any one of its listings states a day" in {
    Broadcast.onScreeningDays(Seq(listing("A"), listing("B", onTheDay))) shouldBe true
    Broadcast.onScreeningDays(Seq(listing("A"), listing("B"))) shouldBe false
    Broadcast.onScreeningDays(Nil) shouldBe false
  }

  "a cluster one of whose listings' days could not be read" should "wait, asking no record" in {
    val unread = listing("Samson i Dalila").copy(screenings = ScreeningDays.Unknown)
    takeOf(Seq(unread), Seq(samson)) shouldBe Left(Nil)
    takeOf(Seq(listing("Samson i Dalila", onTheDay), unread), Seq(samson)) shouldBe Left(Nil)
  }

  "a stage work screening on a production's broadcast day" should "take it saying why, and an encore saying so" in {
    takeOf(Seq(listing("Samson i Dalila", onTheDay)), Seq(samson, macbeth)).map(_.map(t => (t.film, t.line))) shouldBe
      Right(Some((TmdbId(1), "screens on the day 'The Metropolitan Opera 2026/27: Samson et Dalila' (2026) was broadcast, 2026-12-05")))
    // an encore within the run after the broadcast, one of several days screened; a title billing the house marks it
    takeOf(Seq(listing("MetOpera: Samson et Dalila", "2026-12-08", "2027-06-01")), Seq(samson)).map(_.map(t => (t.film, t.line))) shouldBe
      Right(Some((TmdbId(1), "screens after the day 'The Metropolitan Opera 2026/27: Samson et Dalila' (2026) was broadcast, 2026-12-05")))
  }

  it should "take the record broadcast on its day among records of other days, and none of two broadcast on it" in {
    val later = record(4, "Royal Ballet & Opera 2026/27: Samson et Dalila", Some("2027-03-02"))
    taken(Seq(listing("Samson i Dalila", onTheDay)), Seq(samson, later)) shouldBe Some(TmdbId(1))
    taken(Seq(listing("Samson i Dalila", onTheDay)), Seq(samson, record(5, "Opera: Samson et Dalila", Some(onTheDay)))) shouldBe None
  }

  it should "take none for a cluster stating no day, or one whose listings do not all bill a stage work" in {
    taken(Seq(listing("Samson i Dalila")), Seq(samson)) shouldBe None
    taken(Seq(listing("Samson i Dalila", onTheDay), listing("Some Unrelated Film", onTheDay)), Seq(samson)) shouldBe None
  }

  "a cluster's record without a day" should "make the take wait only where every listing's billing fits it and the day is not known yet" in {
    val undated = record(10, "The Metropolitan Opera 2026/27: Samson et Dalila", None)
    val cluster = Seq(listing("Samson i Dalila", onTheDay))
    def waiting(listings: Seq[Listing], records: Seq[(TmdbId, Film)], ids: Set[Int]) =
      Broadcast.take(listings, measured, records)(id => ids(id.value))
    Broadcast.take(cluster, measured, Seq(undated))() shouldBe Right(None)
    waiting(cluster, Seq(undated), Set(10)) shouldBe Left(Seq(TmdbId(10)))
    waiting(cluster, Seq(undated, undated, record(11, undated._2.title, None)), Set(10)) shouldBe Left(Seq(TmdbId(10)))
    waiting(cluster, Seq(samson, undated), Set(1)).map(_.map(_.film)) shouldBe Right(Some(TmdbId(1)))
    waiting(cluster, Seq(record(12, "The Metropolitan Opera 2026/27: Macbeth", None)), Set(12)) shouldBe Right(None)
    waiting(cluster, Seq(undated), Set(11)) shouldBe Right(None)
    // a listing the record contradicts stands against it: the other listing's billing fits it alone
    waiting(cluster :+ FilmTable.listing(Multikino, "Samson i Dalila", year = Some(1949)).copy(screenings = cluster.head.screenings),
      Seq(undated), Set(10)) shouldBe Right(None)
    // a cluster stating no day waits on none
    waiting(Seq(listing("Samson i Dalila")), Seq(undated), Set(10)) shouldBe Right(None)
  }

  "the film databases' productions" should "be read only for a record every listing's billing fits but by its banner" in {
    var asked = 0
    def read(listings: Seq[Listing], records: Seq[(TmdbId, Film)], answer: Answer[Seq[Film]] = Answer.Known(Nil)) = {
      asked = 0
      val result = Broadcast.take(listings, measured, records, () => { asked += 1; answer })()
      (result, asked)
    }
    val paris = listing("Opéra National de Paris: La Fanciulla del West", "2027-01-23")
    // a record fitting outright, or not of the listing's work at all, asks none
    read(Seq(listing("La Fanciulla del West", "2027-01-23")), Seq(fanciulla))._2 shouldBe 0
    read(Seq(paris), Seq(macbeth))._2 shouldBe 0
    // one of two listings contradicting the record: the production is not asked for either
    read(Seq(paris, FilmTable.listing(Multikino, "La Fanciulla del West", year = Some(1949)).copy(screenings = paris.screenings)),
      Seq(fanciulla))._2 shouldBe 0
    // a record fitting but for the banner, among others, asks once; an answer not known yet waits
    read(Seq(paris), Seq(macbeth, fanciulla)) shouldBe ((Right(None), 1))
    read(Seq(paris), Seq(macbeth, fanciulla), Answer.Unknown) shouldBe ((Left(Nil), 1))
  }

  it should "credit a record's production with the director the listing credits, whatever other works that production bills" in {
    val banner = FilmTable.listing(Multikino, "Opéra National de Paris: Macbeth", director = Some("Louisa Proske"))
      .copy(screenings = ScreeningDays.of(Seq(day("2026-10-17"))))
    def credited(production: Film) = Broadcast.take(Seq(banner), measured, Seq(macbeth), () => Answer.Known(Seq(production)))()
      .toOption.flatten.map(_.film)
    val met = Film("The Metropolitan Opera: Macbeth", directors = Some(Seq("Louisa Proske")))
    credited(met) shouldBe Some(TmdbId(2))
    credited(met.copy(directors = Some(Seq("Phyllida Lloyd")))) shouldBe None
    // the production bills a second work beside the listing's: still the listing's work's production
    credited(met.copy(alternativeTitles = Seq("Samson et Dalila"))) shouldBe Some(TmdbId(2))
  }

  "a billing" should "fit a record only by one of the listing's works, its season, its year and its director" in {
    val seasoned = listing("OPERA 2026/2027 - SAMSON I DALILA- RETRANSMISJA", onTheDay)
    // another work's record on the day is none of the listing's; a double bill billing the listing's work is
    taken(Seq(listing("Samson i Dalila", onTheDay)), Seq(macbeth.copy(_2 = macbeth._2.copy(released = Some(day(onTheDay)))))) shouldBe None
    taken(Seq(listing("Samson i Dalila", onTheDay)), Seq(record(6, "The Metropolitan Opera 2026/27: Macbeth", Some(onTheDay),
      alternatives = Seq("Samson et Dalila")))) shouldBe Some(TmdbId(6))
    // a season the listing names: a record naming none stands, one naming another season does not
    taken(Seq(seasoned), Seq(record(7, "The Metropolitan Opera: Samson et Dalila", Some(onTheDay)))) shouldBe Some(TmdbId(7))
    taken(Seq(seasoned), Seq(samson)) shouldBe Some(TmdbId(1))
    taken(Seq(seasoned), Seq(record(8, "The Metropolitan Opera 2025/26: Samson et Dalila", Some(onTheDay)))) shouldBe None
    // a year or a director the record contradicts, each alone
    def stated(year: Option[Int], director: Option[String]) =
      FilmTable.listing(Multikino, "Samson i Dalila", year = year, director = director).copy(screenings = ScreeningDays.of(Seq(day(onTheDay))))
    taken(Seq(stated(Some(1949), None)), Seq(samson)) shouldBe None
    taken(Seq(stated(None, Some("Cecil B. DeMille"))), Seq(samson._1 -> samson._2.copy(directors = Some(Seq("Someone Else"))))) shouldBe None
    taken(Seq(stated(Some(2026), Some("Cecil B. DeMille"))), Seq(samson._1 -> samson._2.copy(directors = Some(Seq("Cecil B. DeMille"))))) shouldBe
      Some(TmdbId(1))
  }

  it should "read a year the venue states from the model's reading, and a listings site's from the listing's own facts" in {
    val aged = (l: Listing) => measured(l).copy(year = Some(1949))
    val own  = listing("Samson i Dalila", onTheDay)
    takeOf(Seq(own), Seq(samson), aged).toOption.flatten shouldBe None
    takeOf(Seq(own.copy(page = Some("https://www.flicks.co.uk/movie/samson/"))), Seq(samson), aged).toOption.flatten.map(_.film) shouldBe Some(TmdbId(1))
  }

  it should "read a work after the season only where the listing names its season" in {
    taken(Seq(listing("Samson et Dalila na ekranie 2026/27", onTheDay)), Seq(samson)) shouldBe Some(TmdbId(1))
    taken(Seq(listing("Samson et Dalila na ekranie", onTheDay)), Seq(samson)) shouldBe None
  }

  it should "read the words a listing adds to its work as a banner where no season is named" in {
    val shown = record(30, "The Metropolitan Opera 2026/27: Samson et Dalila na ekranie", Some(onTheDay), alternatives = Seq("Samson et Dalila"))
    taken(Seq(listing("Samson et Dalila na ekranie", onTheDay)), Seq(shown)) shouldBe None
    taken(Seq(listing("Samson et Dalila na ekranie 2026/27", onTheDay)), Seq(shown)) shouldBe Some(TmdbId(30))
  }

  it should "spell the record's house by its banner, a tag in brackets set apart as a piece of its own" in {
    // a title billing another house in a bracketed tag
    taken(Seq(listing("Macbeth (Opera de Paris)", "2026-10-17")), Seq(macbeth)) shouldBe None
    taken(Seq(listing("Macbeth (Met Opera)", "2026-10-17")), Seq(macbeth)) shouldBe Some(TmdbId(2))
    // four letters make a word of the banner, none of a digit run or a number-bearing token
    taken(Seq(listing("Wien: Macbeth", "2026-10-17")), Seq(macbeth)) shouldBe None
    taken(Seq(listing("2026: Macbeth", "2026-10-17")), Seq(macbeth)) shouldBe Some(TmdbId(2))
    taken(Seq(listing("Dolby70: Macbeth", "2026-10-17")), Seq(macbeth)) shouldBe None
    // two words at least of the house, or all of the banner's
    val rbo = record(20, "Royal Ballet & Opera 2026/27: Macbeth", Some("2026-10-17"))
    taken(Seq(listing("Royal Ballet Opera Covent: Macbeth", "2026-10-17")), Seq(rbo)) shouldBe Some(TmdbId(20))
    taken(Seq(listing("Opera Covent: Macbeth", "2026-10-17")), Seq(rbo)) shouldBe None
  }

  "a title" should "bill a production when a stage work and a banner of a house stand together" in {
    // a piece opening with the work bills it only where the season is named: here none, so its words are a banner
    Broadcast.billsAProduction("Macbeth - Macbeth na ekranie") shouldBe true
    Broadcast.billsAProduction("The Metropolitan Opera: Macbeth") shouldBe true
    Broadcast.billsAProduction("Macbeth") shouldBe false
    Broadcast.billsAProduction("The Metropolitan Opera") shouldBe false
    Broadcast.billsAProduction("Metropolitan Opera Macbeth") shouldBe false
  }

  private val relayTitle = "NT Live: All My Sons"
  private val aired      = LocalDate.parse("2019-05-14")
  private val oldVic     = Film("National Theatre Live: All My Sons", year = Some(2019), directors = Some(Seq("Jeremy Herrin")), released = Some(aired))
  private def relay(title: String = relayTitle): Listing = listing(title, "2026-10-10", "2026-10-11")
  private def newer(id: Int, released: String, title: String = oldVic.title): (TmdbId, Film) =
    TmdbId(id) -> oldVic.copy(year = Some(2026), directors = Some(Seq("Ivo van Hove")), released = Some(day(released)))
      .copy(title = title)
  private def supersededBy(others: Seq[(TmdbId, Film)], listings: Seq[Listing] = Seq(relay())): Option[String] =
    Broadcast.superseded(listings, measured, oldVic, others)

  "a relay's take" should "be superseded by a newer record of its title broadcast within its run before the screenings" in {
    supersededBy(Seq(newer(9, "2026-04-16"))) shouldBe Some(
      "it screens from 2026-10-10, over a year after its record was broadcast (2019-05-14), and 'National Theatre Live: All My Sons' (2026) was broadcast 2026-04-16")
    // the run is a year before the first day to the last day, both ends in it, the old broadcast's own day not
    supersededBy(Seq(newer(9, "2025-10-10"))).isDefined shouldBe true
    supersededBy(Seq(newer(9, "2025-10-09"))) shouldBe None
    supersededBy(Seq(newer(9, "2026-10-11"))).isDefined shouldBe true
    supersededBy(Seq(newer(9, "2026-10-12"))) shouldBe None
    supersededBy(Seq(newer(9, "2019-05-14"))) shouldBe None
    // another title is no newer record of this one
    supersededBy(Seq(newer(9, "2026-04-16", title = "National Theatre Live: Hamlet"))) shouldBe None
  }

  it should "name the latest of several newer records, the higher id of two broadcast on one day" in {
    supersededBy(Seq(newer(9, "2026-04-16"), newer(8, "2026-05-20"), newer(7, "2026-03-01"))).exists(_.endsWith("2026-05-20")) shouldBe true
    supersededBy(Seq(newer(9, "2026-04-16"), newer(10, "2026-04-16", title = "NATIONAL THEATRE LIVE: ALL MY SONS"))).exists(_.contains("'NATIONAL THEATRE LIVE")) shouldBe true
    supersededBy(Seq(newer(10, "2026-04-16", title = "NATIONAL THEATRE LIVE: ALL MY SONS"), newer(9, "2026-04-16"))).exists(_.contains("'NATIONAL THEATRE LIVE")) shouldBe true
  }

  it should "stand unless every listing is a relay of the record" in {
    supersededBy(Seq(newer(9, "2026-04-16")), Seq(relay(), relay("All My Sons"))) shouldBe None
    supersededBy(Seq(newer(9, "2026-04-16")), Seq(relay(), relay("NT Live: All My Sons"))).isDefined shouldBe true
    supersededBy(Seq(newer(9, "2026-04-16")), Nil) shouldBe None
  }
}
