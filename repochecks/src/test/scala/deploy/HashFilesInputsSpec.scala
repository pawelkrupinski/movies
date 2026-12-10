package deploy

import java.nio.file.{FileSystems, Files, Path, Paths}

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * A CACHE KEY'S `hashFiles(...)` INPUTS EXIST: GitHub hashes a path that matches nothing as nothing, so a renamed, moved
 * or gitignored input (ios/Package.resolved, which `ios/.gitignore` lists and no checkout ever holds) leaves the key
 * resting on the other inputs only, and the entry it was meant to invalidate on a change to the missing one never is.
 */
class HashFilesInputsSpec extends AnyFlatSpec with Matchers {

  private val HashFiles = """hashFiles\(([^)]*)\)""".r
  private val Quoted    = """'([^']+)'""".r

  /** Every path or glob a `hashFiles(...)` call of `text` names, one (call line, pattern) pair each. */
  private def inputs(text: String): Seq[(Int, String)] =
    text.linesIterator.zipWithIndex.flatMap { (line, at) =>
      HashFiles.findAllMatchIn(line).flatMap(call => Quoted.findAllMatchIn(call.group(1)).map(q => (at + 1, q.group(1))))
    }.toSeq

  private lazy val tracked: Seq[Path] = {
    val root = Paths.get(".")
    val walk = Files.walk(root)
    try walk.iterator().asScala.filter(Files.isRegularFile(_)).map(root.relativize).toList
    finally walk.close()
  }

  private def matchesSomething(pattern: String): Boolean =
    if (!pattern.exists("*?[{".contains(_))) Files.exists(Paths.get(pattern))
    else {
      val matcher = FileSystems.getDefault.getPathMatcher(s"glob:$pattern")
      tracked.exists(matcher.matches)
    }

  "every workflow's hashFiles input" should "name a file or a glob that matches one" in {
    val missing = for {
      file          <- RepoFile.workflows().map(_.getName).sorted
      (line, input) <- inputs(RepoFile.withoutComments(RepoFile.read(s".github/workflows/$file")))
      if !matchesSomething(input)
    } yield s"$file:$line hashFiles('$input') matches no file"
    withClue("a hashFiles input that matches nothing: ")(missing shouldBe empty)
  }

  "the input reader" should "read every quoted path of a call, and only of hashFiles" in {
    inputs("key: ${{ hashFiles('a/b.txt', 'c/**') }}-${{ other('x') }}") shouldBe Seq(1 -> "a/b.txt", 1 -> "c/**")
  }
}
