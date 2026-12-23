package controllers

import org.apache.pekko.util.ByteString
import play.api.test.FakeRequest

/** A gzip-accepting client's side of a request: the request it sends and the body it reads back. */
object GzipExchange {

  /** A GET of `path` from a client that accepts gzip, as browsers send it. */
  def gzipRequest(path: String) = FakeRequest("GET", path).withHeaders("Accept-Encoding" -> "gzip, deflate")

  /** A gzipped response body as the text it carries. */
  def gunzip(bytes: ByteString): String = tools.GzipText.decompress(bytes.toArray)
}
