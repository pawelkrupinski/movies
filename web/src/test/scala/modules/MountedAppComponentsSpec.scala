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
 *  for as long as it lived, and restoring the global afterwards would not help: the suites run in parallel there. It is
 *  restored all the same (`withUkApplication`) for the mutation run, whose one JVM runs the module's suites one at a time. */
class MountedAppComponentsSpec extends AnyFlatSpec with Matchers {

  private def ukComponents(): AppComponents =
    new AppComponents(
      AppLoader.mountedAt(ApplicationLoader.Context.create(Environment.simple(mode = Mode.Test)), Country.UnitedKingdom),
      Env.of(), Country.UnitedKingdom, MongoAddress.Disabled)

  private def location(components: AppComponents, path: String): Option[String] =
    redirectLocation(route(components.application, FakeRequest(GET, path)).get)

  /** The UK application booted for `body`, then stopped, and the process-wide prefix its boot published put back: a JVM
   *  running the suites one after another (stryker4s's one test-runner JVM a module, which does not honour build.sbt's
   *  fork groups) then reads the root again in every suite after this one. */
  private def withUkApplication[A](body: AppComponents => A): A = {
    val before = _root_.router.RoutesPrefix.prefix
    val components = ukComponents()
    try body(components)
    finally {
      Await.result(components.application.stop(), tools.SpecTimeouts.Io)
      _root_.router.RoutesPrefix.setPrefix(before)
    }
  }

  "The application mounted at /uk/" should "route under the prefix and redirect inside it" in withUkApplication { components =>
    status(route(components.application, FakeRequest(GET, "/health")).get) shouldBe 200
    status(route(components.application, FakeRequest(GET, "/uk/health")).get) shouldBe 200
    // A redirect the router builds from the request, and one built by a generated reverse route.
    location(components, "/uk/canterbury") shouldBe Some("/uk/canterbury/")
    location(components, "/uk/canterbury/film") shouldBe Some("/uk/canterbury/movie")
    // What makes this suite's JVM private: the global every other suite's reverse routes read now says /uk/.
    _root_.router.RoutesPrefix.prefix shouldBe "/uk/"
  }

  // After the case above and this one's own boot, the JVM reads the root again, as every suite run after this one expects.
  it should "put the process-wide prefix back once stopped" in {
    withUkApplication(_ => _root_.router.RoutesPrefix.prefix shouldBe "/uk/")
    _root_.router.RoutesPrefix.prefix shouldBe "/"
  }
}
