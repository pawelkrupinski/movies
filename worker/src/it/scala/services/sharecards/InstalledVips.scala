package services.sharecards

import java.nio.file.Path

import org.scalatest.Assertions
import org.scalatest.matchers.should.Matchers

/** The machine's own vips, for the cases that run it as a child. */
trait InstalledVips { self: Assertions & Matchers =>

  /** The vips on the search path; the test is cancelled where there is none. */
  protected def installedVips(): VipsPosterShrinker.Binary = {
    val vips = VipsPosterShrinker.locate(settings.ProcessConfiguration.resolve().executableSearchPath)
    assume(vips.isDefined, "vips is not installed")
    vips.get
  }

  /** A progressive JPEG of noise that `vips` draws in `directory`, saved with `options`. */
  protected def progressiveNoise(vips: VipsPosterShrinker.Binary, directory: Path, width: Int, height: Int, options: String*): Path = {
    val (noise, bytes, poster) = (directory.resolve("n.v").toString, directory.resolve("u.v").toString, directory.resolve("p.jpg"))
    run(vips, "gaussnoise", noise, width.toString, height.toString)
    run(vips, "cast", noise, bytes, "uchar")
    run(vips, Seq("jpegsave", bytes, poster.toString, "--interlace") ++ options*)
    poster
  }

  protected def run(vips: VipsPosterShrinker.Binary, arguments: String*): Unit = {
    new ProcessBuilder((vips.value +: arguments)*).inheritIO().start().waitFor() shouldBe 0
    ()
  }
}
