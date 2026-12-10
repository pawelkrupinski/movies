package services.sharecards

import tools.ScratchDirectories
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ShareCardTestKit.*

import java.nio.file.Files

/** The cases of [[PosterMemoryCapSpec]] that run a real vips child (or a stand-in script as one). */
class PosterMemoryCapIntegrationSpec extends AnyFlatSpec with Matchers with ScratchDirectories with InstalledVips {

  "The progressive pre-check" should "let a real 2764×4096 progressive poster render" in {
    val vips = installedVips()
    val poster = progressiveNoise(vips, tempDirectory("progressive-"), 2764, 4096, "--Q", "85", "--subsample-mode", "off")
    new VipsPosterShrinker(binary = Some(vips)).coverSlot(poster).map(i => (i.getWidth, i.getHeight)) shouldBe Right((420, 630))
  }

  "A giant progressive JPEG" should "leave a normal-sized progressive poster to vips" in {
    val (bin, ran) = PosterMemoryCapSpec.fakeVips(exit = 1)
    new VipsPosterShrinker(binary = Some(VipsPosterShrinker.Binary(bin))).coverSlot(PosterMemoryCapSpec.jpegHeader(780, 1144, progressive = true))
    Files.exists(ran) shouldBe true
  }

  "A vips child that hits its cap" should "fail only itself: no decode of the same poster in the JVM" in {
    val (bin, ran) = PosterMemoryCapSpec.fakeVips(exit = 134)                              // SIGABRT, as libjpeg's "Insufficient memory"
    val poster = Files.write(tempFile("poster-", ".jpg"), posterJpeg)
    new VipsPosterShrinker(binary = Some(VipsPosterShrinker.Binary(bin))).coverSlot(poster) shouldBe Left(PosterFailure.VipsCap)
    Files.exists(ran) shouldBe true
  }
}
