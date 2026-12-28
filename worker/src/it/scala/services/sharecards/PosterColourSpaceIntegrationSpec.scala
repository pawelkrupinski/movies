package services.sharecards

import tools.ScratchDirectories
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.awt.image.BufferedImage
import java.nio.file.Path

/** The cases of [[PosterColourSpaceSpec]] that render through a real vips child, or need one to make the CMYK fixture. */
class PosterColourSpaceIntegrationSpec extends AnyFlatSpec with Matchers with ScratchDirectories with InstalledVips {

  import PosterColourSpaceSpec.{file, image, posters, rendersThrough}

  /** A CMYK JPEG, made by vips (the JDK cannot write one). */
  private def cmykJpeg(vips: VipsPosterShrinker.Binary): Path = {
    val dir = tempDirectory("cmyk-")
    val png = file(image(BufferedImage.TYPE_INT_RGB), "png")
    run(vips, "colourspace", png.toString, dir.resolve("c.v").toString, "cmyk")
    run(vips, "jpegsave", dir.resolve("c.v").toString, dir.resolve("cmyk.jpg").toString)
    dir.resolve("cmyk.jpg")
  }

  for (what, poster) <- posters do {
    s"$what" should "render through vips" in {
      rendersThrough(new VipsPosterShrinker(binary = Some(installedVips())), poster)
    }
  }

  "A CMYK JPEG" should "render through vips" in {
    val vips = installedVips()
    rendersThrough(new VipsPosterShrinker(binary = Some(vips)), () => cmykJpeg(vips))
  }

  it should "render through the JDK decode" in {
    val cmyk = cmykJpeg(installedVips())
    rendersThrough(new VipsPosterShrinker(binary = None), () => cmyk)
  }
}
