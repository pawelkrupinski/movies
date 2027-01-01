package services.sharecards

import models.CardId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ShareCardTestKit.*

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.time.Instant

/** Covers existing behaviour; no production change. What the store does with the files it is given and the ones it finds. */
class ShareCardStoreFilesSpec extends AnyFlatSpec with Matchers {

  private val film = CardId("f0123456789abcd")

  "A card write" should "refuse bytes that are not a JPEG, leaving no file" in {
    val store = tempStore()
    an[IllegalArgumentException] should be thrownBy store.writeAtomically(store.cardPath(film), "GIF89a".getBytes(StandardCharsets.US_ASCII), "v1")
    Files.exists(store.cardPath(film)) shouldBe false
  }

  "A store that has written nothing" should "list nothing, whether or not its directories exist" in {
    val store = tempStore()
    store.list() shouldBe empty
    Files.delete(store.root.resolve(ShareCardStore.BaseDir))
    Files.delete(store.root.resolve(ShareCardStore.PosterDir))
    store.list() shouldBe empty
  }

  "A stamp" should "skip a field with no value and read the others" in {
    val store = tempStore()
    val text  = "kinowo:v=7;junk;p=5".getBytes(StandardCharsets.US_ASCII)
    val length = text.length + 2
    val jpeg  = Array[Byte](0xff.toByte, 0xd8.toByte, 0xff.toByte, 0xfe.toByte, (length >> 8).toByte, length.toByte) ++ text ++ Array[Byte](0xff.toByte, 0xd9.toByte)
    Files.write(store.cardPath(film), jpeg)
    store.version(store.cardPath(film))   shouldBe Some("7")
    store.published(store.cardPath(film)) shouldBe Some(Instant.ofEpochSecond(5))
    store.asked(store.cardPath(film))     shouldBe None
  }

  "Deleting a file" should "say false for one that is not there, and for one it cannot delete" in {
    val store = tempStore()
    store.writeAtomically(store.cardPath(film), posterJpeg, "v1")
    val listed = store.list().head
    store.delete(listed) shouldBe true
    store.delete(listed) shouldBe false
    // A non-empty directory at the card's path: deleting it is an IOException, not "already gone".
    Files.createDirectories(store.cardPath(film).resolve("inside"))
    store.delete(listed) shouldBe false
  }
}
