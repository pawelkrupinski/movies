package tools

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import testsupport.SourceTrees

/** Text-level helpers for the source lints (`NoWallClockInTestsSpec`, `NoSwallowedFailureSpec`,
 *  `DocCommentPlacementSpec`, `CollectionRetentionSpec` and the other lints under `tools`): they read
 *  the repository's own `.scala` files from the build root through the trees they declare (testsupport.SourceTrees),
 *  so the test-impact selection runs them on a change under any of those trees. */
object ScalaSourceScan {

  val MainRoots: SourceTrees = SourceTrees("base/src/main", "common/src/main", "geodata/src/main", "http/src/main", "identity/src/main", "scrapers/src/main", "web/src/main", "worker/src/main")

  /** Every test-side tree: specs, integration and page specs, fixtures, the shared testkit and the it trees' itkit
   *  (`quality` compiles the vendored ratchets library's sources and has no tree of its own). */
  val TestRoots: SourceTrees = SourceTrees(
    "base/src/test", "http/src/test", "http/src/fixtures", "common/src/test", "identity/src/test", "scrapers/src/test", "scrapers/src/fixtures", "testkit/src", "itkit/src", "web/src/test", "common/src/it", "web/src/it", "web/src/page",
    "worker/src/test", "worker/src/it", "worker/src/fixtures", "e2e/src/test")

  /** One class/def parameter that has a default: where, whose, and the default's text. */
  final case class ParameterDefault(path: Path, owner: String, name: String, default: String) {
    def label: String = s"$path: $owner.$name"
  }

  private val Header = """\b(?:class|trait|def)\s+([\w$]+)\s*(?:\[[^\]]*\])?\s*(?=\()""".r
  private val Parameter =
    """(?s)^\s*(?:@\w+\s+)*(?:(?:private(?:\[\w+\])?|protected|override|implicit|using|final|val|var)\s+)*([\w$]+)\s*:(.*?)=(?!>)(.*)$""".r

  /** Every defaulted parameter of every class/trait/def signature under `roots`, each
   *  clause of a curried signature included — what the default-parameter lints scan. */
  def parameterDefaults(roots: SourceTrees): Seq[ParameterDefault] = scalaFiles(roots).flatMap { path =>
    val src = codeOf(path)
    Header.findAllMatchIn(src).flatMap { header =>
      // Every clause of the signature: `(a)(b)(using c)`.
      Iterator.iterate(Option(header.end)) {
        case Some(open) =>
          val next = src.indexWhere(!_.isWhitespace, closingParen(src, open) + 1)
          Option.when(next > 0 && src(next) == '(')(next)
        case None => None
      }.takeWhile(_.isDefined).flatten.flatMap { open =>
        topLevelParts(argumentsAt(src, open)).collect {
          case Parameter(name, _, default) => ParameterDefault(path, header.group(1), name, default)
        }
      }
    }.toSeq
  }

  def scalaFiles(roots: SourceTrees): Seq[Path] = roots.scalaFiles

  /** The Twirl templates under `roots` — Scala expressions spliced into HTML and JS. */
  def twirlFiles(roots: SourceTrees): Seq[Path] = roots.files(".scala.html")

  /** The browser-side sources under `roots` — plain `.js` and non-Twirl `.html`, which run as JavaScript, not Scala. */
  def browserFiles(roots: SourceTrees): Seq[Path] =
    (roots.files(".js") ++ roots.files(".html").filterNot(_.toString.endsWith(".scala.html"))).sortBy(_.toString)

  /** A runnable program under a test tree — `def main` outside a `*Spec.scala`: a backfill, recorder,
   *  probe or bench run by an operator, not a spec. The spec lints skip it; the program rules hold it. */
  def isProgram(p: Path): Boolean = !p.toString.endsWith("Spec.scala") && definesMain(read(p))

  private val MainDefinition = """(?m)^\s*(?:override\s+)?def main\(""".r

  /** Whether `source` defines a `main` — a definition opening its line, outside any comment — not merely names one
   *  in a string or a comment, as this scan does. */
  def definesMain(source: String): Boolean = MainDefinition.findFirstIn(source.linesIterator.map(code).mkString("\n")).isDefined

  def read(p: Path): String = new String(Files.readAllBytes(p), StandardCharsets.UTF_8)

  /** The line with any `//` comment dropped, or "" for a Scaladoc/block-comment line. */
  def code(line: String): String = {
    val trimmed = line.trim
    if trimmed.startsWith("*") || trimmed.startsWith("/*") then ""
    else {
      val slashes = Iterator.iterate(line.indexOf("//"))(i => line.indexOf("//", i + 1))
        .takeWhile(_ >= 0)
        .find(i => line.substring(0, i).count(_ == '"') % 2 == 0)
      slashes.fold(line)(line.substring(0, _))
    }
  }

  /** `path`'s source with comments dropped line by line (line numbers preserved). */
  def codeOf(p: Path): String = read(p).linesIterator.map(code).mkString("\n")

  /** `path`'s lines numbered `lines` (1-based), each as `path:n: text` for a failure message. */
  def quoted(p: Path, lines: Seq[Int]): Seq[String] =
    if lines.isEmpty then Nil
    else { val raw = read(p).linesIterator.toIndexedSeq; lines.map(n => s"$p:$n: ${raw(n - 1).trim}") }

  /** The comment-free code of every file under `roots`, its runnable programs aside. */
  def specCode(roots: SourceTrees): Seq[(Path, String)] = scalaFiles(roots).filterNot(isProgram).map(p => p -> codeOf(p))

  /** The lines `lines` flags in `sources` (each file's path and comment-free code), quoted, but in no file `allow` lists. */
  def offenders(sources: Seq[(Path, String)], lines: String => Seq[Int], allow: Map[String, String]): Seq[String] =
    sources.filterNot { case (p, _) => allow.contains(p.toString) }.flatMap { case (p, src) => quoted(p, lines(src)) }

  /** The index of the `)` matching the `(` at `open`, or the text's end. */
  def closingParen(text: String, open: Int): Int = {
    var depth = 0
    var i     = open
    while i < text.length do {
      text(i) match {
        case '(' => depth += 1
        case ')' =>
          depth -= 1
          if depth == 0 then return i
        case _ =>
      }
      i += 1
    }
    text.length
  }

  /** The argument text of the call whose `(` is at `open`. */
  def argumentsAt(text: String, open: Int): String =
    text.substring(open + 1, math.max(open + 1, closingParen(text, open)))

  /** `text` split on its top-level commas — the parameters of one clause. */
  def topLevelParts(text: String): Seq[String] = {
    val parts = Vector.newBuilder[String]
    var depth = 0
    var from  = 0
    text.indices.foreach { i =>
      text(i) match {
        case '(' | '[' | '{' => depth += 1
        case ')' | ']' | '}' => depth -= 1
        case ',' if depth == 0 => parts += text.substring(from, i); from = i + 1
        case _ =>
      }
    }
    (parts += text.substring(from)).result().filter(_.trim.nonEmpty)
  }
}
