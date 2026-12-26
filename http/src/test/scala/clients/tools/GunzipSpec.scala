package clients.tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.Gunzip

import java.io.ByteArrayOutputStream
import java.nio.charset.StandardCharsets
import java.util.zip.GZIPOutputStream

class GunzipSpec extends AnyFlatSpec with Matchers {

  private def gzip(bytes: Array[Byte]): Array[Byte] = {
    val bos = new ByteArrayOutputStream()
    val gz  = new GZIPOutputStream(bos)
    try gz.write(bytes) finally gz.close()
    bos.toByteArray
  }

  private val Json = """{"id":42,"title":"hello"}"""

  "Gunzip.decode" should "pass non-gzip bytes through unchanged" in {
    val raw = Json.getBytes(StandardCharsets.UTF_8)
    Gunzip.decode(raw) shouldBe raw
  }

  it should "decode a single-gzipped payload" in {
    val original = Json.getBytes(StandardCharsets.UTF_8)
    val once     = gzip(original)
    once.head & 0xFF shouldBe 0x1F
    Gunzip.decode(once) shouldBe original
  }

  // Reproduces the prod TMDB symptom: response arrives with one
  // Content-Encoding: gzip header but the body is actually gzipped
  // twice (origin gzip + CDN gzip). A single GZIPInputStream pass
  // succeeds but the output is still gzip-magic-prefixed bytes.
  it should "unwrap a double-gzipped payload" in {
    val original = Json.getBytes(StandardCharsets.UTF_8)
    val twice    = gzip(gzip(original))
    twice.head & 0xFF shouldBe 0x1F
    Gunzip.decode(twice) shouldBe original
  }

  it should "fail naming the layer when the gzip magic is present but the stream is corrupt" in {
    val bogus = Array[Byte](0x1F.toByte, 0x8B.toByte, 0x08, 0x00, 0x00, 0x00, 0x00, 0x00)
    val thrown = the[java.util.zip.ZipException] thrownBy Gunzip.decode(bogus)
    thrown.getMessage should include("gzip layer 1")
    thrown.getCause should not be null
  }

  it should "handle an empty array" in {
    Gunzip.decode(Array.emptyByteArray) shouldBe Array.emptyByteArray
  }

  it should "unwrap at most four layers, leaving what lies beneath them as it is" in {
    val original = Json.getBytes(StandardCharsets.UTF_8)
    val fiveDeep = (1 to 5).foldLeft(original)((inner, _) => gzip(inner))
    val decoded  = Gunzip.decode(fiveDeep)
    Gunzip.startsWithGzipMagic(decoded) shouldBe true
    Gunzip.decode(decoded) shouldBe original
  }

  it should "read two bytes of gzip magic as a layer, which then does not decompress" in {
    val thrown = the[java.util.zip.ZipException] thrownBy Gunzip.decode(Array[Byte](0x1F.toByte, 0x8B.toByte))
    thrown.getMessage shouldBe "gzip layer 1 of 2 bytes does not decompress"
    Gunzip.startsWithGzipMagic(Array[Byte](0x1F.toByte)) shouldBe false
    Gunzip.startsWithGzipMagic(Array[Byte](0x1F.toByte, 0x8A.toByte)) shouldBe false
  }
}
