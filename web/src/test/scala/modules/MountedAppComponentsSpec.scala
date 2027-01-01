package modules

import scala.concurrent.Await

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.test.FakeRequest
import play.api.test.Helpers.{GET, redirectLocation, route, status, defaultAwaitTimeout, writeableOf_AnyContentAsEmpty}
import play.api.{ApplicationLoader, Environment, Mode}
import settings.MongoAddress
import tools.Env

/** The UK deployment as production boots it: mounted at `/uk/` (`AppLoader.mountedAt`), its router matching under the
 *  prefix and its redirects carrying it.
 *
 *  THIS SUITE RUNS IN A TEST JVM OF ITS OWN (build.sbt's `GlobalRoutesPrefixSuites`), and must. Booting a mounted
 *  application publishes the prefix to Play's process-wide `router.RoutesPrefix` (the generated `withPrefix`), which every
 *  generated reverse route (`controllers.routes.*`, read by ~27 templates and 8 controllers) reads on each call. Booted in
 *  the JVM the other web suites share, it turned ~10 of them (every spec rendering or redirecting to `/`) into `/uk/`
 *  for as long as it lived, and restoring the global afterwards would not help: the suites run in parallel there. */
class MountedAppComponentsSpec extends AnyFlatSpec with Matchers {

  private def ukComponents(): AppComponents =
    new AppComponents(
      AppLoader.mountedAt(ApplicationLoader.Context.create(Environment.simple(mode = Mode.Test)), Country.UnitedKingdom),
      Env.of(), Country.UnitedKingdom, MongoAddress.Disabled)

  private def location(components: AppComponents, path: String): Option[String] =
    redirectLocation(route(components.application, FakeRequest(GET, path)).get)

  "The application mounted at /uk/" should "route under the prefix and redirect inside it" in {
    val components = ukComponents()
    try {
      status(route(components.application, FakeRequest(GET, "/health")).get) shouldBe 200
      status(route(components.application, FakeRequest(GET, "/uk/health")).get) shouldBe 200
      // A redirect the router builds from the request, and one built by a generated reverse route.
      location(components, "/uk/canterbury") shouldBe Some("/uk/canterbury/")
      location(components, "/uk/canterbury/film") shouldBe Some("/uk/canterbury/movie")
      // What makes this suite's JVM private: the global every other suite's reverse routes read now says /uk/.
      _root_.router.RoutesPrefix.prefix shouldBe "/uk/"
    } finally Await.result(components.application.stop(), tools.SpecTimeouts.Io)
  }
}
