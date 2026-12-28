package clients.tools

import tools.GetOnlyHttpFetch

import java.nio.charset.StandardCharsets

/** A GET-only `HttpFetch` whose answer is the raw bytes `respond(url)` -- return them, or throw to model the upstream
 *  failing for that URL. For a spec about a byte read (`getBytes`: a poster, a legacy single-byte page) where the wire's
 *  bytes must reach the subject undecoded; `get` is those bytes decoded as UTF-8, which is lossy for a single-byte
 *  page exactly as `RealHttpFetch`'s is. [[ScriptedByUrlHttpFetch]]'s twin for bytes. */
open class BytesByUrlHttpFetch(respond: String => Array[Byte]) extends GetOnlyHttpFetch {
  override def get(url: String): String           = new String(respond(url), StandardCharsets.UTF_8)
  override def getBytes(url: String): Array[Byte] = respond(url)
}
