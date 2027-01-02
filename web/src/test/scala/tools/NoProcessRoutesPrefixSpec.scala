package tools

import testsupport.SourceTrees
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.Files

/** The generated `controllers.routes.*` (a template's bare `routes.*`) build their URLs on `router.RoutesPrefix`, one
 *  mutable value for the whole JVM that whichever router was booted last wrote. Production code builds URLs from its
 *  application's `SiteUrls` instead.
 *
 *  Scala and Twirl sources alike; comment lines are ignored. */
class NoProcessRoutesPrefixSpec extends AnyFlatSpec with Matchers {

  private val webMain = SourceTrees("web/src/main")

  private val ProcessPrefix = """(?<![\w.])(controllers\.)?routes\.[A-Z]|\bRoutesPrefix\.""".r

  private def isComment(line: String): Boolean = {
    val trimmed = line.trim
    trimmed.startsWith("//") || trimmed.startsWith("*") || trimmed.startsWith("/*") || trimmed.startsWith("@*")
  }

  "Production web code" should "build every URL from its application's SiteUrls, never the process-wide reverse routes" in {
    val sources = webMain.scalaFiles ++ webMain.files(".scala.html")
    sources should not be empty
    val offenders = sources.distinct.flatMap { path =>
      new String(Files.readAllBytes(path), StandardCharsets.UTF_8).linesIterator.zipWithIndex.collect {
        case (line, index) if !isComment(line) && ProcessPrefix.findFirstIn(line).isDefined => s"$path:${index + 1}: ${line.trim}"
      }
    }
    offenders shouldBe empty
  }
}
