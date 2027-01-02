package tools

import scala.util.Using
import java.nio.charset.StandardCharsets
import java.security.MessageDigest

/** Content fingerprints. SHA-1 is plenty for "did these inputs change" and short
 *  enough to sit on a document; nothing here is a security boundary. */
object Digest {
  def sha1Hex(s: String): String = hex("SHA-1", s)

  /** SHA-256, for the share-card store's versions (a card's inputs, a poster's URL). */
  def sha256Hex(s: String): String = hex("SHA-256", s)

  /** 64 bits of `text`, two MurmurHash3 seeds: stable across runs (unlike `hashCode`), as a stored digest must be, and
   *  far cheaper than a SHA. What the identity model's receipts, cluster keys and stored documents are digested by. */
  def murmur64(text: String): Long =
    (scala.util.hashing.MurmurHash3.stringHash(text, 0x2f1d7a3b).toLong << 32) |
      (scala.util.hashing.MurmurHash3.stringHash(text, 0x6c8e9cf5).toLong & 0xffffffffL)

  /** A strong HTTP ETag naming `s` by its content: a quoted 16-hex-char SHA-256 prefix. For a
   *  body with no meaningful timestamp, whose identity IS its bytes (the app catalog, a user's
   *  hidden films, a picker fragment). */
  def contentEtag(s: String): String = "\"" + sha256Hex(s).take(16) + "\""

  /** SHA-1 over the compiled bytes of `classes`: what changes when any of their code does. A class
   *  whose bytes cannot be read (no class file on the classpath) counts by its name alone. */
  def classesHex(classes: Seq[Class[?]]): String = {
    val digest = MessageDigest.getInstance("SHA-1")
    classes.foreach { cls =>
      digest.update(cls.getName.getBytes(StandardCharsets.UTF_8))
      Option(cls.getResourceAsStream(s"/${cls.getName.replace('.', '/')}.class")).foreach { in =>
        Using.resource(in)(open => digest.update(open.readAllBytes()))
      }
    }
    hexFormat.formatHex(digest.digest())
  }

  // `HexFormat`, not `f"$b%02x"` per byte: that was a `String.format` — a parse of the pattern and
  // a Formatter — for every byte of every digest, and `FilmId` derives each film's id through
  // here: 11% of a busy US worker's allocation (JFR, 2026-09-30). Same lowercase hex.
  private val hexFormat = java.util.HexFormat.of()

  private def hex(algorithm: String, s: String): String =
    hexFormat.formatHex(MessageDigest.getInstance(algorithm).digest(s.getBytes(StandardCharsets.UTF_8)))
}
