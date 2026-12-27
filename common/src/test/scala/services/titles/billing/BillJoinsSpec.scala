package services.titles.billing

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class BillJoinsSpec extends AnyFlatSpec with Matchers {

  "headingBanner" should "read a banner word, a colon and a title after it, in lower case" in {
    BillJoins.headingBanner("Triple: Der Herr der Ringe") shouldBe Some("triple")
    BillJoins.headingBanner("  DOUBLE : Alien") shouldBe Some("double")
    BillJoins.headingBanner("Quadruple:Alien") shouldBe Some("quadruple")
    BillJoins.headingBanner("Triple 9") shouldBe None
    BillJoins.headingBanner("Double Trouble") shouldBe None
    BillJoins.headingBanner("Triple:") shouldBe None
    BillJoins.headingBanner("Triple: 9") shouldBe None
    BillJoins.headingBanner("A Triple: Alien") shouldBe None
  }

  "foldedMarker" should "name the marker a title bills several films by, beside other words" in {
    BillJoins.foldedMarker("Lord Of The Rings Triple (Extended Version)") shouldBe Some("triple")
    BillJoins.foldedMarker("Triple Frontier") shouldBe None
    BillJoins.foldedMarker("Triple 9") shouldBe None
    BillJoins.foldedMarker("Dune Trilogy") shouldBe Some("trilogy")
    BillJoins.foldedMarker("Dune Trilogie") shouldBe Some("trilogie")
    BillJoins.foldedMarker("Dune Trylogia") shouldBe Some("trylogia")
    BillJoins.foldedMarker("Dune Trylogii") shouldBe Some("trylogii")
    BillJoins.foldedMarker("Minimaraton Superman i Supergirl") shouldBe Some("minimaraton")
    BillJoins.foldedMarker("Horror Marathon") shouldBe Some("marathon")
    BillJoins.foldedMarker("Alien back to back Aliens") shouldBe Some("back to back")
    BillJoins.foldedMarker("Noc filmow grozy") shouldBe Some("noc filmow")
    BillJoins.foldedMarker("Noc horrorow filmowych Wroclaw") shouldBe Some("noc horrorow filmowych")
    BillJoins.foldedMarker("Wroclaw Blok filmów krótkometrażowych") shouldBe Some("blok filmow krotkometrazowych")
    BillJoins.foldedMarker("Wroclaw Pokaz shortów") shouldBe Some("pokaz shortow")
    BillJoins.foldedMarker("Berlin Shorts Programme") shouldBe Some("shorts programme")
    BillJoins.foldedMarker("Berlin Short Films Showcase") shouldBe Some("short films showcase")
    BillJoins.foldedMarker("Berlin Shorts Attack") shouldBe Some("shorts")
    BillJoins.foldedMarker("Berlin Shortfilm Tag") shouldBe Some("shortfilm")
    BillJoins.foldedMarker("Berlin Short Films Tag") shouldBe Some("short films")
    BillJoins.foldedMarker("Kurzfilmtag Oktober") shouldBe Some("kurzfilmtag")
    BillJoins.foldedMarker("Programa de cortos Madrid") shouldBe Some("programa de cortos")
    BillJoins.foldedMarker("Noche de cortometrajes Madrid") shouldBe Some("noche de cortometrajes")
    BillJoins.foldedMarker("Back to the Future Parts 1-3") shouldBe Some("parts 1 3")
    BillJoins.foldedMarker("Teil 1 & 2 Dune") shouldBe Some("teil 1 2")
    BillJoins.foldedMarker("Dune Vol. 1 & 2") shouldBe Some("vol 1 2")
    BillJoins.foldedMarker("Dune części 1 i 2") shouldBe Some("czesci 1 i 2")
    BillJoins.foldedMarker("Dune parts ii and iii") shouldBe Some("parts ii and iii")
    BillJoins.foldedMarker("Dune part iv iv") shouldBe Some("part iv iv")
    BillJoins.foldedMarker("Dune part 1 and 2x") shouldBe None
    BillJoins.foldedMarker("Alien") shouldBe None
  }

  it should "need other words beside the marker, of more than one character and a letter" in {
    BillJoins.foldedMarker("Marathon") shouldBe None
    BillJoins.foldedMarker("Double Feature") shouldBe None
    BillJoins.foldedMarker("Marathon 2") shouldBe None
    BillJoins.foldedMarker("A Marathon") shouldBe None
    BillJoins.foldedMarker("1 Marathon 22") shouldBe None
    BillJoins.foldedMarker("Marathon Ab") shouldBe Some("marathon")
    BillJoins.foldedMarker("Marathon 2x") shouldBe Some("marathon")
    BillJoins.foldedMarker("Ab Marathon") shouldBe Some("marathon")
    BillJoins.foldedMarker("") shouldBe None
  }

  "billedOne" should "return the one title a programme word annotates after a dash" in {
    BillJoins.billedOne("Inna Mamusia - maraton") shouldBe Some("Inna Mamusia")
    BillJoins.billedOne("  Inna Mamusia  –  maraton  ") shouldBe Some("Inna Mamusia")
    BillJoins.billedOne("Inna Mamusia — maraton") shouldBe Some("Inna Mamusia")
    BillJoins.billedOne("Inna Mamusia - Shorts Programme") shouldBe Some("Inna Mamusia")
  }

  it should "give nothing for a trilogy, a heading marker, a plus, other tails, or more than two parts" in {
    BillJoins.billedOne("DUNE - Trilogie") shouldBe None
    BillJoins.billedOne("Maraton Horrorów") shouldBe None
    BillJoins.billedOne("Maraton - Horrorów") shouldBe None
    BillJoins.billedOne("Alien + Aliens - maraton") shouldBe None
    BillJoins.billedOne("Inna Mamusia - maraton - extra") shouldBe None
    BillJoins.billedOne("Inna Mamusia - maraton filmow") shouldBe None
    BillJoins.billedOne("Inna Mamusia") shouldBe None
    BillJoins.billedOne("123 - maraton") shouldBe None
    BillJoins.billedOne("Inna-Mamusia-maraton") shouldBe None
  }

  "slashPieces" should "cut a billing at a spaced double slash" in {
    BillJoins.slashPieces("Alien // Aliens") shouldBe Seq("Alien", "Aliens")
    BillJoins.slashPieces("Alien // Aliens // Alien 3") shouldBe Seq("Alien", "Aliens", "Alien 3")
    BillJoins.slashPieces("Alien//Aliens") shouldBe Seq("Alien//Aliens")
    BillJoins.slashPieces("Alien / Aliens") shouldBe Seq("Alien / Aliens")
    BillJoins.slashPieces("Alien") shouldBe Seq("Alien")
  }

  "billPieces" should "cut at a spaced plus, always" in {
    BillJoins.billPieces("Alien + Aliens") shouldBe Seq("Alien", "Aliens")
    BillJoins.billPieces("A + B") shouldBe Seq("A", "B")
    BillJoins.billPieces("Alien") shouldBe Seq("Alien")
    BillJoins.billPieces("") shouldBe Seq("")
  }

  it should "cut an unspaced plus only between two pieces of two words or more" in {
    BillJoins.billPieces("We're Going on a Bear Hunt+Tiger Who Came to Tea") shouldBe Seq("We're Going on a Bear Hunt", "Tiger Who Came to Tea")
    BillJoins.billPieces("Love+War") shouldBe Seq("Love+War")
    BillJoins.billPieces("Q+A") shouldBe Seq("Q+A")
    BillJoins.billPieces("RB+O 2026/27") shouldBe Seq("RB+O 2026/27")
    BillJoins.billPieces("Big Bear+Tiger") shouldBe Seq("Big Bear+Tiger")
    BillJoins.billPieces("Bear+Big Tiger") shouldBe Seq("Bear+Big Tiger")
    BillJoins.billPieces("Big Bear+Big Tiger") shouldBe Seq("Big Bear", "Big Tiger")
    BillJoins.billPieces("Big a+Big Tiger") shouldBe Seq("Big a+Big Tiger")
    BillJoins.billPieces("Big 22+Big Tiger") shouldBe Seq("Big 22+Big Tiger")
    BillJoins.billPieces("Big Bear+Big Tiger+Big Cat") shouldBe Seq("Big Bear+Big Tiger+Big Cat")
    BillJoins.billPieces("Big Bear+Big Tiger + Big Cat") shouldBe Seq("Big Bear", "Big Tiger", "Big Cat")
    BillJoins.billPieces("Big Bear + Big Bear+Big Tiger") shouldBe Seq("Big Bear", "Big Bear", "Big Tiger")
    BillJoins.billPieces("a Bear+Big Tiger") shouldBe Seq("a Bear+Big Tiger")
    BillJoins.billPieces("22 Bear+Big Tiger") shouldBe Seq("22 Bear+Big Tiger")
    BillJoins.billPieces("b2 Bear+Big Tiger") shouldBe Seq("b2 Bear", "Big Tiger")
    BillJoins.billPieces("Ab Bear+Cd Tiger") shouldBe Seq("Ab Bear", "Cd Tiger")
  }

  "joinsWorks" should "see a spaced plus, or an unspaced one that cuts" in {
    BillJoins.joinsWorks("Alien + Aliens") shouldBe true
    BillJoins.joinsWorks("Big Bear+Big Tiger") shouldBe true
    BillJoins.joinsWorks("Love+War") shouldBe false
    BillJoins.joinsWorks("Alien") shouldBe false
    BillJoins.joinsWorks("") shouldBe false
  }
}
