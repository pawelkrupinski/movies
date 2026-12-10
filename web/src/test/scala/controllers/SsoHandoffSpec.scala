package controllers

import models.UserId

import models.User
import org.scalatest.OptionValues.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.mvc.Session

import java.time.Instant

/** The handoff decisions, with no request, store or code mint: [[SsoHandoff]] over plain values. */
class SsoHandoffSpec extends AnyFlatSpec with Matchers {

  private val UkBase = models.Country.UnitedKingdom.webUrl.value
  private val user   = User(UserId("u1"), "google", "sub", Some("a@b.c"), Some("A"), None, Instant.EPOCH, Instant.EPOCH)

  private def ask(city: Option[String] = None, picksCity: Boolean = false, next: Option[String] = None,
                  bind: Option[String] = None, sameOrigin: Boolean = false, user: Option[User] = Some(user)) =
    SsoHandoff.Ask(UkBase, picksCity, city, next, bind, sameOrigin, user)

  "SsoHandoff.leg" should "land signed out on the bare target, with no pairing" in {
    SsoHandoff.leg(ask(user = None)) shouldBe SsoHandoff.Leg.Go(s"$UkBase/")
  }

  it should "land on the picker when the visitor named a country but no valid city" in {
    SsoHandoff.leg(ask(user = None, picksCity = true)) shouldBe SsoHandoff.Leg.Go(s"$UkBase/${LandingController.PickCityQuery}")
    SsoHandoff.leg(ask(user = None, city = Some("nowhere"))) shouldBe SsoHandoff.Leg.Go(s"$UkBase/${LandingController.PickCityQuery}")
  }

  it should "land on the city a valid slug names" in {
    val slug = models.Country.UnitedKingdom.cities.head.slug
    SsoHandoff.leg(ask(user = None, city = Some(slug.value))) shouldBe SsoHandoff.Leg.Go(s"$UkBase/$slug/")
  }

  it should "land without a handoff when the origin is shared" in {
    SsoHandoff.leg(ask(sameOrigin = true)) shouldBe SsoHandoff.Leg.Go(s"$UkBase/")
  }

  it should "send a signed-in visitor without a binding to the far side's finish" in {
    SsoHandoff.leg(ask()) shouldBe SsoHandoff.Leg.Go(s"$UkBase${SsoController.SsoFinishPath}")
    SsoHandoff.leg(ask(bind = Some(""))) shouldBe SsoHandoff.Leg.Go(s"$UkBase${SsoController.SsoFinishPath}")
  }

  it should "mint a code for the binding, carrying the picker marker and an allowlisted next" in {
    val leg = SsoHandoff.leg(ask(bind = Some("b1"), picksCity = true, next = Some(UkBase)))
    val mint = leg.asInstanceOf[SsoHandoff.Leg.Mint]
    mint.user shouldBe user
    mint.binding shouldBe "b1"
    mint.onward shouldBe Seq(LandingController.PickCityParam -> LandingController.PickCityValue, "next" -> UkBase)
    SsoHandoff.mintedUrl(mint, "C0DE") should startWith(s"$UkBase${SsoController.SsoFinishPath}?code=C0DE")
  }

  it should "drop a next that is no deployed country" in {
    val mint = SsoHandoff.leg(ask(bind = Some("b1"), next = Some("https://evil.example"))).asInstanceOf[SsoHandoff.Leg.Mint]
    mint.onward shouldBe Nil
  }

  "SsoHandoff.bindingSibling" should "ask for a binding only on a codeless arrival at a paired origin" in {
    SsoHandoff.bindingSibling(None, Some("https://x")).value shouldBe "https://x"
    SsoHandoff.bindingSibling(Some("c"), Some("https://x")) shouldBe None
    SsoHandoff.bindingSibling(None, None) shouldBe None
  }

  "SsoHandoff.sessionAfter" should "sign the user in only when the code named one" in {
    val cleared = Session(Map("keep" -> "1"))
    SsoHandoff.sessionAfter(cleared, None) shouldBe cleared
    SsoHandoff.sessionAfter(cleared, Some(user)) shouldBe SignedInUser.establish(cleared, user)
  }
}
