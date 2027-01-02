package modules

import scala.concurrent.Await

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.test.FakeRequest
import play.api.test.Helpers.{GET, contentAsString, redirectLocation, route, status, defaultAwaitTimeout, writeableOf_AnyContentAsEmpty}
import play.api.{ApplicationLoader, Environment, Mode}
import settings.MongoAddress
import tools.Env

/** A deployment as production boots it: mounted at its country's path (`AppLoader.mountedAt`), its router matching under the
 *  prefix, and every URL it builds -- redirects and page markup -- carrying it. The prefix is the application's own
 *  `SiteUrls` value, so two applications with different prefixes in one JVM each build their own. */
class MountedAppComponentsSpec extends AnyFlatSpec with Matchers {

  private def components(country: Country): AppComponents =
    new AppComponents(
      AppLoader.mountedAt(ApplicationLoader.Context.create(Environment.simple(mode = Mode.Test)), country),
      Env.of(), country, MongoAddress.Disabled)

  private def location(app: AppComponents, path: String): Option[String] =
    redirectLocation(route(app.application, FakeRequest(GET, path)).get)

  private def page(app: AppComponents, path: String): String =
    contentAsString(route(app.application, FakeRequest(GET, path)).get)

  private def withApplication[A](country: Country)(body: AppComponents => A): A = {
    val app = components(country)
    try body(app)
    finally Await.result(app.application.stop(), tools.SpecTimeouts.Io)
  }

  "The application mounted at /uk/" should "route under the prefix and redirect inside it" in withApplication(Country.UnitedKingdom) { uk =>
    status(route(uk.application, FakeRequest(GET, "/health")).get) shouldBe 200
    status(route(uk.application, FakeRequest(GET, "/uk/health")).get) shouldBe 200
    // A redirect the router builds from the request, and one built by a reverse route.
    location(uk, "/uk/canterbury") shouldBe Some("/uk/canterbury/")
    location(uk, "/uk/canterbury/film") shouldBe Some("/uk/canterbury/movie")
  }

  "Two applications mounted at different paths in one JVM" should "each build their own URLs" in
    withApplication(Country.UnitedKingdom) { uk =>
      withApplication(Country.Germany) { germany =>
        // The UK one was booted first: a process-wide prefix would now say /de/ for both.
        val ukPage     = page(uk, "/uk/privacy-policy")
        val germanPage = page(germany, "/de/privacy-policy")
        ukPage should include("""href="/uk/assets/img/favicon.png"""")
        ukPage should not include "/de/assets/"
        germanPage should include("""href="/de/assets/img/favicon.png"""")
        germanPage should not include "/uk/assets/"
      }
    }
}
