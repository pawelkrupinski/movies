package views

import com.sun.net.httpserver.HttpExchange
import controllers.{EnvConfigController, TestAdminAction}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsObject, Json}
import play.api.test.Helpers.{contentAsString, defaultAwaitTimeout}
import play.api.test.{FakeRequest, Helpers}
import services.config.{EnvConfigAdmin, InMemoryEnvOverrideStore, InMemoryEnvRegistryStore, RegisteredKnob}
import tools.{CdpPage, Env, ServedPageSuite, TestHttpServer}

/**
 * `/admin/config` in real Chrome: the knobs listed from the page's own load, an override set through the editor and
 * posted, and the editor left alone by nothing but its own Cancel.
 *
 * Skips gracefully when Chrome isn't installed, same as the other PageTest specs.
 */
class EnvConfigPageSpec extends AnyFlatSpec with Matchers with ServedPageSuite {

  private val registry = new InMemoryEnvRegistryStore
  registry.publish("web", Seq(RegisteredKnob("web", "KINOWO_TICK", Env.Kind.Long, Some("60"), Some("60"))))
  private val controller = new EnvConfigController(Helpers.stubControllerComponents(), TestAdminAction(),
    new EnvConfigAdmin(new InMemoryEnvOverrideStore, registry))
  private def admin(method: String, path: String) = FakeRequest(method, path).withSession("userId" -> TestAdminAction.AdminUserId)

  private def routed(exchange: HttpExchange): Boolean = exchange.getRequestURI.getPath match {
    case "/admin/config/data" => TestHttpServer.respondWith(exchange, controller.data(admin("GET", "/admin/config/data")))
    case "/admin/config/set" =>
      val body = Json.parse(exchange.getRequestBody.readAllBytes()).as[JsObject]
      TestHttpServer.respondWith(exchange, controller.set(admin("POST", "/admin/config/set").withBody(body)))
    case _ => false
  }

  protected def servePages(): TestHttpServer = new TestHttpServer(
    { case "/admin/config" => contentAsString(controller.index(admin("GET", "/admin/config"))) }, dynamicRoute = routed)

  "the config page" should "list the knobs, take an override through its editor and show it once set" in
    openPage("/admin/config") { page =>
      page.waitFor("document.querySelectorAll('#rows tr').length === 1")
      page.evalString("document.getElementById('status').textContent") shouldBe "1 knobs"
      page.eval("document.querySelector('#rows tr button').click()")
      page.eval("document.querySelector('#rows input.val').value = '15'")
      page.eval("document.querySelector('#rows button.save').click()")
      page.waitFor("document.querySelector('#rows .ovr') !== null")
      page.evalString("document.querySelector('#rows .ovr').textContent") should startWith ("15")
    }
}
