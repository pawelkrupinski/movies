package modules

import scala.concurrent.Await

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.test.FakeRequest
import play.api.test.Helpers.{GET, status, route, defaultAwaitTimeout, writeableOf_AnyContentAsEmpty}
import play.api.{ApplicationLoader, Environment, Mode}
import settings.MongoAddress
import tools.Env

/** The Play-side composition root, built as production builds it (`AppComponents`, the filter chain, the error
 *  handler, the generated router and every area's controllers) over a DISABLED Mongo: the deployment's wiring graph
 *  resolves, serves its operational endpoints at the host root and releases every pool it created on shutdown. */
class AppComponentsSpec extends AnyFlatSpec with Matchers {

  // The application is built at the root: mounting a country under a prefix (`AppLoader.mountedAt`) publishes it to the process-wide
  // `router.RoutesPrefix`, which every other spec's reverse routes read. The mounted boot is MountedAppComponentsSpec, in a JVM of its own.
  private def components(): AppComponents =
    new AppComponents(
      ApplicationLoader.Context.create(Environment.simple(mode = Mode.Test)),
      Env.of(), Country.default, MongoAddress.Disabled)

  private def healthStatus(components: AppComponents): Int =
    status(route(components.application, FakeRequest(GET, "/health")).get)

  "The application's composition root" should "build the router over every controller, and serve /health at the host root" in {
    val components = this.components()
    try {
      healthStatus(components) shouldBe 200
      // Every documented route has a handler behind it: the router was generated over every controller.
      components.router.documentation should not be empty
      components.router.documentation.foreach { case (method, path, _) =>
        withClue(s"$method $path")(path should startWith("/"))
      }
    } finally Await.result(components.application.stop(), tools.SpecTimeouts.Io)
  }

  it should "release every pool the wiring created when the application stops" in {
    val components = this.components()
    components.managedResources.open should be >= 1
    Await.result(components.application.stop(), tools.SpecTimeouts.Io)
    components.managedResources.open shouldBe 0
    components.managedResources.unterminated shouldBe empty
  }
}
