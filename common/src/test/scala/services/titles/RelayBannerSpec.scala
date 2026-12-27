package services.titles

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RelayBannerSpec extends AnyFlatSpec with Matchers {

  "billed" should "see a stage house's banner" in {
    RelayBanner.billed("Tosca (ROH)") shouldBe true
    RelayBanner.billed("Bolshoi Ballet: Swan Lake") shouldBe true
  }

  it should "see a title rule's relay banner" in {
    RelayBanner.billed("NT Live: Hay Fever") shouldBe true
    RelayBanner.billed("The Met Opera: Carmen") shouldBe true
    RelayBanner.billed("Exhibition On Screen: Monet") shouldBe true
  }

  it should "see a broadcaster's name wherever the box office puts it" in {
    RelayBanner.billed("Golden Boy (NT Live)") shouldBe true
    RelayBanner.billed("Screening: NTL - Hay Fever (12A TBC)") shouldBe true
    RelayBanner.billed("MetOpera: Carmen (2009)") shouldBe true
    RelayBanner.billed("Hamlet - NTLive") shouldBe true
    RelayBanner.billed("Hamlet at National Theatre Live") shouldBe true
    RelayBanner.billed("Hay Fever, National Theatre at Home") shouldBe true
    RelayBanner.billed("Van Gogh - exhibition on screen") shouldBe true
  }

  it should "read nothing into a plain film, or a broadcaster's words apart" in {
    RelayBanner.billed("Alien") shouldBe false
    RelayBanner.billed("Live and Let Die") shouldBe false
    RelayBanner.billed("NT") shouldBe false
    RelayBanner.billed("National Theatre") shouldBe false
    RelayBanner.billed("Live NT") shouldBe false
    RelayBanner.billed("") shouldBe false
  }

  it should "answer alike when asked twice, and for the titles of a listing, any of which may bill" in {
    RelayBanner.billed("Tosca (ROH)") shouldBe RelayBanner.billed("Tosca (ROH)")
    RelayBanner.billed(Seq("Alien", "Tosca (ROH)")) shouldBe true
    RelayBanner.billed(Seq("Alien", "Aliens")) shouldBe false
    RelayBanner.billed(Seq.empty[String]) shouldBe false
  }
}
