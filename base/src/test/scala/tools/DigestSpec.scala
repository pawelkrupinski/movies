package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The digests are stored — a film's id, a share card's version — so their text must never move. */
class DigestSpec extends AnyFlatSpec with Matchers {
  "Digest" should "give the standard lowercase SHA-1 and SHA-256 hex" in {
    Digest.sha1Hex("abc") shouldBe "a9993e364706816aba3e25717850c26c9cd0d89d"
    Digest.sha256Hex("abc") shouldBe "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    Digest.sha1Hex("") shouldBe "da39a3ee5e6b4b0d3255bfef95601890afd80709"
    Digest.sha1Hex("Łódź|2026") shouldBe java.security.MessageDigest.getInstance("SHA-1")
      .digest("Łódź|2026".getBytes("UTF-8")).map(b => f"${b & 0xff}%02x").mkString
  }

  "classesHex" should "fingerprint a class by its compiled bytes, not its name alone" in {
    val cls = classOf[DigestSpec]
    Digest.classesHex(Seq(cls)) shouldBe Digest.classesHex(Seq(cls))
    Digest.classesHex(Seq(cls)) should not be Digest.sha1Hex(cls.getName)
    Digest.classesHex(Seq(cls, classOf[Digest.type])) should not be Digest.classesHex(Seq(cls))
  }

  it should "digest each class's name, then its class file's bytes" in {
    val cls   = classOf[DigestSpec]
    val bytes = cls.getResourceAsStream(s"/${cls.getName.replace('.', '/')}.class").readAllBytes()
    val sha1  = java.security.MessageDigest.getInstance("SHA-1")
    sha1.update(cls.getName.getBytes("UTF-8"))
    sha1.update(bytes)
    Digest.classesHex(Seq(cls)) shouldBe sha1.digest().map(b => f"${b & 0xff}%02x").mkString
  }

  "contentEtag" should "quote the SHA-256's first 16 hex characters" in {
    Digest.contentEtag("abc") shouldBe "\"ba7816bf8f01cfea\""
  }

  "murmur64" should "be the two-seed MurmurHash3 every stored identity digest was written with" in {
    import scala.util.hashing.MurmurHash3.stringHash
    for text <- Seq("", "Lalka", "pl|Kino Muza|Lalka\u0000x") do {
      Digest.murmur64(text) shouldBe ((stringHash(text, 0x2f1d7a3b).toLong << 32) | (stringHash(text, 0x6c8e9cf5).toLong & 0xffffffffL))
    }
    Digest.murmur64("Lalka") should not be Digest.murmur64("Lalka ")
  }
}
