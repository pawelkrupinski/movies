package tools

import scala.util.Using
import java.io.ByteArrayInputStream
import java.util.zip.{GZIPInputStream, ZipException}

import scala.util.control.NonFatal

/** Decompresses a gzipped byte payload, looping while the output still
 *  carries the gzip magic prefix `1F 8B`. TMDB (or its CDN) sometimes
 *  double-wraps responses: the body is `gzip(gzip(json))` with a single
 *  `Content-Encoding: gzip` header, so one round of `GZIPInputStream`
 *  succeeds but the JSON parser is still handed gzip bytes. Looping
 *  unwraps as many layers as we find; a cap of 4 keeps the loop
 *  bounded in the (impossible) pathological case.
 *
 *  Non-gzip input passes through unchanged. A layer that carries the
 *  magic but does not decompress is a failed read: a `ZipException`
 *  naming the layer, its cause the decoder's error (it used to hand the
 *  still-compressed bytes on, which a parser then refused for the wrong
 *  reason). */
object Gunzip {

  private val MaxDepth = 4

  def decode(bytes: Array[Byte]): Array[Byte] = decode(bytes, 0)

  private def decode(bytes: Array[Byte], depth: Int): Array[Byte] = {
    if depth == MaxDepth || !startsWithGzipMagic(bytes) then bytes
    else decode(layer(bytes, depth), depth + 1)
  }

  private def layer(bytes: Array[Byte], depth: Int): Array[Byte] =
    try {
      Using.resource(new GZIPInputStream(new ByteArrayInputStream(bytes)))(_.readAllBytes())
    } catch {
      case NonFatal(failure) =>
        val unreadable = new ZipException(s"gzip layer ${depth + 1} of ${bytes.length} bytes does not decompress")
        unreadable.initCause(failure)
        throw unreadable
    }

  def startsWithGzipMagic(bytes: Array[Byte]): Boolean =
    bytes.length >= 2 && (bytes(0) & 0xFF) == 0x1F && (bytes(1) & 0xFF) == 0x8B
}
