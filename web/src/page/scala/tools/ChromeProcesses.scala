package tools

import play.api.libs.json.{JsValue, Json}

import java.net.URI

/** The pids of one kind of Chrome process (`browser`, `renderer`), asked of the browser itself over its DevTools port. */
trait ChromeProcesses {
  protected def processIds(chrome: Chrome, processType: String): Seq[Long] = {
    val version = Json.parse(Chrome.httpGet(s"http://${Chrome.Loopback}:${chrome.debuggingPort}/json/version"))
    val browser = new CdpPage(URI.create((version \ "webSocketDebuggerUrl").as[String]))
    try (browser.send("SystemInfo.getProcessInfo") \ "processInfo").as[Seq[JsValue]]
      .collect { case p if (p \ "type").as[String] == processType => (p \ "id").as[Long] }
    finally browser.close()
  }
}
