package services.sharecards

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{OgCardRenderer, ScratchDirectories}

import java.awt.image.BufferedImage
import java.nio.file.Files
import java.nio.file.attribute.PosixFilePermissions
import javax.imageio.ImageIO
import scala.concurrent.duration.*

/** Covers existing behaviour; no production change. The `vips` child is a stand-in shell script, so the spec runs the
 *  same on every machine; the cases with the real binary are in the integration specs. */
class VipsPosterShrinkerSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private def write(name: String, bytes: Array[Byte]) = Files.write(tempFile(name, ".img"), bytes)

  private def png: Array[Byte] = {
    val out = new java.io.ByteArrayOutputStream()
    ImageIO.write(new BufferedImage(40, 60, BufferedImage.TYPE_INT_RGB), "png", out)
    out.toByteArray
  }

  /** A stand-in `vips`: `vips thumbnail <in> <out> ...` runs `body`, with `$3` the output file. */
  private def standIn(body: String): VipsPosterShrinker.Binary = {
    val script = tempFile("stand-in-vips-", ".sh")
    Files.writeString(script, s"#!/bin/sh\n$body\n")
    Files.setPosixFilePermissions(script, PosixFilePermissions.fromString("rwx------"))
    VipsPosterShrinker.Binary(script.toString)
  }

  private def shrinker(binary: VipsPosterShrinker.Binary, timeout: FiniteDuration = 30.seconds) =
    new VipsPosterShrinker(Some(binary), timeout = VipsPosterShrinker.Timeout(timeout))

  "knownFormat" should "recognise the formats vips reads by their leading bytes, and nothing else" in {
    def known(bytes: Array[Byte]) = VipsPosterShrinker.knownFormat(write("head-", bytes))
    known(Array(0xff, 0xd8, 0xff, 0xe0).map(_.toByte)) shouldBe true
    known("RIFF\u0000\u0000\u0000\u0000WEBPVP8 ".getBytes("ISO-8859-1")) shouldBe true
    known(png) shouldBe true
    known("GIF89a".getBytes("ISO-8859-1")) shouldBe true
    known("\u0000\u0000\u0000\u0018ftypavif".getBytes("ISO-8859-1")) shouldBe true
    known("RIFF\u0000\u0000\u0000\u0000WAVEfmt ".getBytes("ISO-8859-1")) shouldBe false
    known("<html>not an image</html>".getBytes("UTF-8")) shouldBe false
    known(Array.emptyByteArray) shouldBe false
  }

  it should "say no for a file that cannot be read" in {
    VipsPosterShrinker.knownFormat(tempDirectory("not-a-file-").resolve("missing.img")) shouldBe false
  }

  "failure" should "blame the cap for exit 97, a signal or an out-of-memory message, and the file otherwise" in {
    VipsPosterShrinker.failure(97, "")                          shouldBe PosterFailure.VipsCap
    VipsPosterShrinker.failure(139, "")                         shouldBe PosterFailure.VipsCap
    VipsPosterShrinker.failure(1, "vips: Out of Memory")        shouldBe PosterFailure.VipsCap
    VipsPosterShrinker.failure(1, "unable to read")             shouldBe PosterFailure.DecodeError
  }

  "A vips child" should "give the card's poster slot when it writes an image" in {
    val written = write("vips-out-", png)
    val slot    = shrinker(standIn(s"cp '$written' \"$$3\"")).coverSlot(write("in-", png))
    slot.map(image => (image.getWidth, image.getHeight)) shouldBe Right((OgCardRenderer.PosterSlotWidth, OgCardRenderer.PosterSlotHeight))
  }

  it should "fail the decode when it exits cleanly without an image" in {
    shrinker(standIn("exit 0")).coverSlot(write("in-", png)) shouldBe Left(PosterFailure.DecodeError)
  }

  it should "fail with its reason when it exits non-zero on an image format it reads" in {
    shrinker(standIn("echo 'vips: unable to read'; exit 1")).coverSlot(write("in-", png)) shouldBe Left(PosterFailure.DecodeError)
    shrinker(standIn("exit 97")).coverSlot(write("in-", png))                              shouldBe Left(PosterFailure.VipsCap)
    shrinker(standIn("echo 'out of memory'; exit 1")).coverSlot(write("in-", png))         shouldBe Left(PosterFailure.VipsCap)
  }

  it should "leave a file of no known format to the JDK decoder when it exits non-zero" in {
    shrinker(standIn("exit 1")).coverSlot(write("in-", "<html>not an image</html>".getBytes("UTF-8"))) shouldBe Left(PosterFailure.DecodeError)
  }

  it should "be killed at the time limit" in {
    // `cat` reads the child's stdin, which nothing closes: it runs until it is killed.
    shrinker(standIn("exec cat"), timeout = 300.millis).coverSlot(write("in-", png)) shouldBe Left(PosterFailure.Timeout)
  }

  it should "fail the decode when the binary is missing" in {
    val missing = VipsPosterShrinker.Binary(tempDirectory("no-vips-").resolve("vips").toString)
    // `/bin/sh` starts, and `exec` of the missing binary fails with 127, a non-zero exit like any other.
    shrinker(missing).coverSlot(write("in-", png)) shouldBe Left(PosterFailure.DecodeError)
  }
}
