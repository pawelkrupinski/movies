package tools

import org.scalatest.{Assertions, BeforeAndAfterAll, Suite}

/** A suite that drives its own pages in one Chrome: the browser and the server of the pages start before its tests and stop after
 *  them. With no Chrome installed nothing is served, and a test asking for a page is cancelled. */
trait ServedPageSuite extends BeforeAndAfterAll with SuiteConfiguration { self: Suite & Assertions =>

  private var chrome: Option[Chrome] = None
  private var served: Option[TestHttpServer] = None

  /** Starts the server of the suite's pages. Asked once, and only when Chrome is there to open them. */
  protected def servePages(): TestHttpServer

  override def beforeAll(): Unit = {
    super.beforeAll()
    chrome = Chrome.tryStart(harness.cdpBrowserBinary)
    served = chrome.map(_ => servePages())
  }

  override def afterAll(): Unit = {
    served.foreach(_.close())
    chrome.foreach(_.close())
    super.afterAll()
  }

  /** Where the suite's pages are served. */
  protected def baseUrl: String = served.fold(cancelled)(_.baseUrl)

  /** `path` of the served pages in a fresh tab, with the in-page helper `scripts` ([[PageScripts]]) installed. */
  protected def openPage[A](path: String, scripts: String*)(body: CdpPage => A): A =
    chrome.fold(cancelled)(_.openPage(baseUrl + path) { page =>
      scripts.foreach(page.useScript)
      body(page)
    })

  private def cancelled: Nothing = cancel(s"Chrome not installed — skipping $suiteName")
}
