package tools

import scala.util.Using
import java.nio.charset.StandardCharsets.UTF_8

/** Text kept gzipped: UTF-8 bytes through gzip and back. A recorded page or JSON answer shrinks several-fold (a Flicks
 *  film page's ~300 KB to ~25 KB, a Curzon estate day's 88 KB to 14 KB), so a body held for a while -- in a store or
 *  in memory -- is held this way. Pure: no state, no IO beyond the byte streams it builds. */
object GzipText {
  def compress(text: String): Array[Byte] = {
    val bytes = new java.io.ByteArrayOutputStream(text.length / 6 + 64)
    val gzip  = new java.util.zip.GZIPOutputStream(bytes)
    Using.resource(gzip)(_.write(text.getBytes(UTF_8)))
    bytes.toByteArray
  }

  /** Throws (an `IOException`) on bytes that are not gzip: a caller decides whether that is a miss or an error. */
  def decompress(stored: Array[Byte]): String = {
    val gzip = new java.util.zip.GZIPInputStream(new java.io.ByteArrayInputStream(stored))
    Using.resource(gzip)(open => new String(open.readAllBytes(), UTF_8))
  }
}
