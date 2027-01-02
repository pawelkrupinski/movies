package tools

import testsupport.SourceTrees
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.Files

/** The generated `controllers.routes.*` (a template's bare `routes.*`) build their URLs on `router.RoutesPrefix`, one
 *  mutable value for the whole JVM that whichever router was booted last wrote. Every web source, production and spec,
 *  builds URLs from a `SiteUrls` instead: a spec reading the global would read another spec's mounted application.
 *
 *  Scala and Twirl sources alike; comment lines are ignored. */
class NoProcessRoutesPrefixSpec extends AnyFlatSpec with Matchers {

  private val webSources = SourceTrees("web/src")

  private val ProcessPrefix = """(?<![\w.])(controllers\.)?routes\.[A-Z]|\bRoutesPrefix\.""".r

  private def isComment(line: String): Boolean = {
    val trimmed = line.trim
    trimmed.startsWith("//") || trimmed.startsWith("*") || trimmed.startsWith("/*") || trimmed.startsWith("@*")
  }

  "The web sources" should "build every URL from a SiteUrls, never the process-wide reverse routes" in {
    val sources = webSources.scalaFiles ++ webSources.files(".scala.html")
    sources should not be empty
    val offenders = sources.distinct.flatMap { path =>
      new String(Files.readAllBytes(path), StandardCharsets.UTF_8).linesIterator.zipWithIndex.collect {
        case (line, index) if !isComment(line) && ProcessPrefix.findFirstIn(line).isDefined => s"$path:${index + 1}: ${line.trim}"
      }
    }
    offenders shouldBe empty
  }
}
