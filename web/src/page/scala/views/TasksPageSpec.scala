package views

import com.sun.net.httpserver.HttpExchange
import controllers.{TaskRunController, TasksController, TestAdminAction}
import models.TaskType
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.test.Helpers.{contentAsString, defaultAwaitTimeout}
import play.api.test.{FakeRequest, Helpers}
import services.tasks.{InMemoryBulkTaskResultStore, InMemoryTaskQueue}
import tools.{CdpPage, ServedPageSuite, TestHttpServer}

import java.time.{Clock, Instant, ZoneOffset}

/**
 * `/tasks` in real Chrome: the queue's counts and active rows rendered from the page's own poll, ages ticked from the
 * SERVER's clock (the page's skew), and a Run button's post answered in the status line.
 *
 * Skips gracefully when Chrome isn't installed, same as the other PageTest specs.
 */
class TasksPageSpec extends AnyFlatSpec with Matchers with ServedPageSuite {

  // Months behind the browser's clock: an age read off the browser's own time would be days, not the minute the server says.
  private val submitted = Instant.parse("2026-06-07T12:00:00Z")
  private val queue     = new InMemoryTaskQueue
  queue.enqueue(TaskType.ScrapeCinema, "scrape|kino-x", submittedAt = submitted)
  private val serverClock = Clock.fixed(submitted.plusSeconds(60), ZoneOffset.UTC)
  private val controller  = new TasksController(Helpers.stubControllerComponents(), TestAdminAction(), queue,
    new InMemoryBulkTaskResultStore, models.Country.Poland, serverClock)
  private val runs = new TaskRunController(Helpers.stubControllerComponents(), TestAdminAction(), queue, serverClock)
  private def admin(method: String, path: String) = FakeRequest(method, path).withSession("userId" -> TestAdminAction.AdminUserId)

  private def routed(exchange: HttpExchange): Boolean = exchange.getRequestURI.getPath match {
    case "/tasks/data" => TestHttpServer.respondWith(exchange, controller.data(admin("GET", "/tasks/data")))
    case run if run.startsWith("/tasks/run/") => TestHttpServer.respondWith(exchange, runs.run(run.stripPrefix("/tasks/run/"))(admin("POST", run)))
    case _ => false
  }

  protected def servePages(): TestHttpServer = new TestHttpServer(
    { case "/tasks" => contentAsString(controller.index(admin("GET", "/tasks"))) }, dynamicRoute = routed)

  private def onPage(body: CdpPage => Any): Unit = openPage("/tasks")(body)

  "the tasks page" should "list the queue's active tasks, aged from the server's clock rather than the browser's" in onPage { page =>
    page.waitFor("document.querySelectorAll('#rows tr .ttype').length === 1")
    page.evalString("document.querySelector('#rows .ttype').textContent") shouldBe "ScrapeCinema"
    page.evalString("document.querySelector('#rows .key').textContent") shouldBe "scrape|kino-x"
    page.evalString("document.querySelector('#rows td.num').textContent") should fullyMatch regex "1m [0-9]s"
    page.evalString("document.getElementById('status').textContent") should startWith ("live · 1 active shown")
    page.evalString("document.querySelector('#counts .pill.waiting .n').textContent") shouldBe "1"
  }

  it should "answer a Run button's post in the status line and show the task it enqueued" in onPage { page =>
    page.waitFor("document.querySelectorAll('#rows tr .ttype').length === 1")
    page.eval("document.querySelector('.runbtn').click()")
    page.waitFor("document.getElementById('runstatus').textContent.indexOf('enqueued') >= 0")
    page.waitFor("document.querySelectorAll('#rows tr .ttype').length === 2")
  }
}
