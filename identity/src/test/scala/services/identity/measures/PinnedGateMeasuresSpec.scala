package services.identity.measures

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.IdentityMeasures.{MissingFilm, MissingListing}
import services.identity.measures.Measure.Category
import services.identity.vocabulary.Hit

/** The pinned gate's relations, one case for each answer a pair of credits or titles can get. */
class PinnedGateMeasuresSpec extends AnyFlatSpec with Matchers {
  import PinnedGateMeasures.*

  "the director relation" should "name which side has no credit, a shared person, a shared name word, a script gap and a difference" in {
    directorRelation(Nil, Seq("Jan Kowalski")) shouldBe MissingListing
    directorRelation(Seq("Jan Kowalski"), Nil) shouldBe MissingFilm
    directorRelation(Seq("Jan Kowalski"), Seq("Jan Kowalski")) shouldBe Category("same_person")
    directorRelation(Seq("Jan Kowalski"), Seq("Anna Kowalski")) shouldBe Category("shared_name")
    directorRelation(Seq("Jan Kowalski"), Seq("Piotr Wolf")) shouldBe Category("different")
    directorRelation(Seq("Jan Kowalski"), Seq("Иван Петров")) shouldBe Category("incomparable")
  }

  private val film = Film("Alpha Night", originalTitle = Some("Beta Dawn"), alternativeTitles = Seq("Gamma Dusk"))
  private def relation(title: String, rawTitle: Option[String] = None) = titleRelation(MeasuredListing(title, rawTitle = rawTitle), film).value

  "the title relation" should "tell an exact title from an original, an alternative, a banner segment, a decoration, shared words and nothing" in {
    relation("Alpha Night") shouldBe "exact"
    relation("Beta Dawn") shouldBe "original"
    relation("Gamma Dusk") shouldBe "alternative"
    relation("Opening Gala: Alpha Night") shouldBe "segment"
    relation("Alpha Night Special Edition") shouldBe "contains"
    relation("Alpha Zed") shouldBe "overlap"
    relation("Zzz Qqq") shouldBe "none"
  }

  it should "read the raw title the venue published as well as the title" in {
    relation("Zzz Qqq", rawTitle = Some("Gamma Dusk")) shouldBe "alternative"
  }

  "the original title relation" should "name a missing original, a film with no titles, a match, shared long words and a disjoint pair" in {
    originalTitleRelation(None, Seq("Alpha")) shouldBe MissingListing
    originalTitleRelation(Some("  "), Seq("Alpha")) shouldBe MissingListing
    originalTitleRelation(Some("Alpha"), Seq(" ")) shouldBe MissingFilm
    originalTitleRelation(Some("Alpha Night"), Seq("alpha-night")) shouldBe Category("match")
    originalTitleRelation(Some("Midnight Express"), Seq("Express Delivery")) shouldBe Category("overlap")
    originalTitleRelation(Some("Midnight Express"), Seq("Another Film")) shouldBe Category("disjoint")
  }

  "the title search" should "rank the film by its best query and count the rivals the listing's title names as closely" in {
    val listing = MeasuredListing("Alpha", originalTitle = Some("Beta"))
    val (mine, rival) = (TmdbId(1), TmdbId(2))
    def hit(id: TmdbId, title: String) = Hit(id, title, None, None, 1.0)
    val answers = Map("Alpha" -> Seq(hit(mine, "Alpha"), hit(rival, "Alpha")), "Beta" -> Seq(hit(rival, "Alpha"), hit(mine, "Alpha")))
    titleSearch(listing, mine, q => answers.get(q)) shouldBe Some(models.TitleSearch("alpha", Some(1), 1))
    titleSearch(listing, TmdbId(3), q => answers.get(q)).map(_.rank) shouldBe Some(None)
  }

  it should "say nothing when no query was answered" in {
    titleSearch(MeasuredListing("Alpha"), TmdbId(1), _ => None) shouldBe None
  }
}
