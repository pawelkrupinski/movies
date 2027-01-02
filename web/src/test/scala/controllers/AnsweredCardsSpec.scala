package controllers

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.mvc.QueryStringBindable

class AnsweredCardsSpec extends AnyFlatSpec with Matchers {
  private val binder = summon[QueryStringBindable[AnsweredCards]]

  "the answered query flag" should "bind answered=true as Shown and answered=false as Hidden" in {
    binder.bind("answered", Map("answered" -> Seq("true"))) shouldBe Some(Right(AnsweredCards.Shown))
    binder.bind("answered", Map("answered" -> Seq("false"))) shouldBe Some(Right(AnsweredCards.Hidden))
  }

  it should "leave an absent parameter to the route's default and reject a value that is no boolean" in {
    binder.bind("answered", Map.empty) shouldBe None
    binder.bind("answered", Map("answered" -> Seq("maybe"))).exists(_.isLeft) shouldBe true
  }

  it should "unbind to the query string the routes always wrote" in {
    binder.unbind("answered", AnsweredCards.Shown) shouldBe "answered=true"
    binder.unbind("answered", AnsweredCards.Hidden) shouldBe "answered=false"
  }

  it should "reverse-route a review link with the same query string" in {
    testsupport.RootUrls.siteUrls.ReviewQueueController.queue(Some("pl"), 20, AnsweredCards.Shown).url shouldBe "/debug/review?country=pl&answered=true"
  }
}
