package services.cinemas.uk

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

/** The Monad box office and Cross Hands shop wire shapes: a recorded answer decodes, a folder or product with every field missing still decodes, a mistyped field reads as absent. */
class MonadWireSpec extends AnyFlatSpec with Matchers {

  "MonadWire" should "decode the recorded list answer's folders with their browse paths" in {
    val answer = Json.parse(FixtureFile.read("test/resources/fixtures/mareel-lerwick/tickets.shetlandarts.org/sales/Ajax/Ajax.svc/FolderGetChildrenPaged.d7b07d36.json").stripPrefix("﻿")).as[MonadWire.ListAnswer]
    val list   = answer.list.get
    list.results.get should not be empty
    list.count shouldBe Some(list.results.get.size)
    list.results.get.flatMap(_.extra.browseUrl) should not be empty
  }

  it should "decode a folder with every field missing, read mistyped fields as absent and refuse a folder that is no object" in {
    val empty = MonadWire.Extra(None, None, None, None, None, None)
    Json.parse("{}").as[MonadWire.Folder] shouldBe MonadWire.Folder(None, None, None, None, None, empty)
    Json.parse("""{"FolderId":4,"ExtraData":"x","WebCopy":{"MAIN":null}}""").as[MonadWire.Folder] shouldBe MonadWire.Folder(None, None, None, None, None, empty)
    Json.parse("""[1]""").asOpt[Seq[MonadWire.Folder]] shouldBe None
  }

  "CrossHandsHallWire" should "decode the recorded shop's products and their variants" in {
    val shop = Json.parse(FixtureFile.read("test/resources/fixtures/cross-hands-hall/crosshandshallandcinema.co.uk/store/films.550cf10e.json")).as[CrossHandsHallWire.Shop]
    shop.items.get.flatMap(_.title) should not be empty
    shop.items.get.flatMap(_.variants).flatMap(_.dateAndTime) should not be empty
    shop.hasNextPage shouldBe false
  }

  it should "decode a shop with no items, a product with every field missing, and a mistyped next page" in {
    Json.parse("{}").as[CrossHandsHallWire.Shop] shouldBe CrossHandsHallWire.Shop(None, false)
    Json.parse("""{"items":[{}],"pagination":{"nextPage":"yes"}}""").as[CrossHandsHallWire.Shop] shouldBe CrossHandsHallWire.Shop(Some(Seq(CrossHandsHallWire.Item(None, None, None, None, Nil))), false)
  }
}
