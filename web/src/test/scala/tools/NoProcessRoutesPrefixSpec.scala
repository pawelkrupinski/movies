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

  /** A `using` / `implicit` parameter clause naming `SiteUrls`, on one line or several. */
  private val ImplicitParameter = """\(\s*(using|implicit)\b[^()]*\bSiteUrls\b""".r
  private val Given            = """\bgiven\b.*\bSiteUrls\b""".r
  /** The one given allowed: the value a class or method was handed, put in scope for the templates it renders, whose
   *  `(implicit urls: controllers.SiteUrls)` takes it. */
  private val TemplateScope = """(private )?given SiteUrls = urls"""

  "The web's Scala" should "take SiteUrls as an ordinary parameter, given only to the templates it renders" in {
    val sources = SourceTrees("web/src/main").scalaFiles.distinct
    sources should not be empty
    val offenders = sources.flatMap { path =>
      val code = new String(Files.readAllBytes(path), StandardCharsets.UTF_8).linesIterator.filterNot(isComment).toSeq
      val implicitly = ImplicitParameter.findAllIn(code.mkString("\n")).map(clause => s"$path: $clause")
      val givens     = code.map(_.trim).filter(line => Given.findFirstIn(line).isDefined && !line.matches(TemplateScope))
      implicitly ++ givens.map(line => s"$path: $line")
    }
    offenders shouldBe empty
  }
}
