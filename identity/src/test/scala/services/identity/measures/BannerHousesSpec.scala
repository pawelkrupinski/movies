package services.identity.measures

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import BannerHouses.Contender

/** Which house a banner names, among the houses whose records bill its works: by its words, else by its works. */
class BannerHousesSpec extends AnyFlatSpec with Matchers {

  "a banner" should "spell a house by two of its words or more, or a one-word house's one, never one word of more" in {
    Contender("Royal Ballet & Opera", spelt = 3, works = 0, named = 4).spells shouldBe true
    Contender("Royal Ballet & Opera", spelt = 2, works = 0, named = 4).spells shouldBe true
    Contender("Glyndebourne", spelt = 1, works = 0, named = 1).spells shouldBe true
    Contender("Love in Maastricht", spelt = 1, works = 0, named = 3).spells shouldBe false
    Contender("Glyndebourne", spelt = 0, works = 0, named = 0).spells shouldBe false
  }

  "the house chosen" should "be none on a tie in words and works" in {
    BannerHouses.chosen(Seq(Contender("a", 2, 1, 2), Contender("b", 2, 1, 2))) shouldBe None
  }

  it should "be a sole house billing two works, or the house billing more works or more of the banner's words than the next" in {
    BannerHouses.chosen(Seq(Contender("a", 0, 2))) shouldBe Some(Contender("a", 0, 2))
    BannerHouses.chosen(Seq(Contender("a", 1, 3, 3), Contender("b", 1, 2, 3))) shouldBe Some(Contender("a", 1, 3, 3))
    BannerHouses.chosen(Seq(Contender("a", 1, 2, 3), Contender("b", 0, 5, 3))) shouldBe Some(Contender("a", 1, 2, 3))
  }
}
