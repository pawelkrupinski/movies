package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import testsupport.SourceTrees

import java.nio.file.Path

/** The display rules the web, iOS and Android all implement are each held by ONE vector file of `test/resources/`
 *  that every client's tests read (the owner, 2026-11-22: a display change goes to all three clients in the same
 *  change). `test/resources/display-vectors.tsv` names, per vector, the reader file(s) of each client, or `n/a: <why>`
 *  for a client without the rule. This holds the table to the trees: a listed reader that does not load its vector,
 *  a vector a client's tests read with no row (or a row saying `n/a` for a client that reads it), and a vector one
 *  client reads alone without saying why, all fail -- so a new vector read by only some clients cannot land. */
class DisplayVectorsReadSpec extends AnyFlatSpec with Matchers {

  import DisplayVectorsReadSpec.loads

  private val Clients = Seq("web", "ios", "android")

  /** Each client's test trees (declared as literals, SourceTrees' rule). The web's include `testkit`, which holds
   *  the sync contract's Scala loader. */
  private val Trees: Map[String, SourceTrees] = Map(
    "web"     -> SourceTrees("web/src/test", "web/src/page", "testkit/src/main/scala/tools/contracts"),
    "ios"     -> SourceTrees("ios/Tests"),
    "android" -> SourceTrees("android/app/src/test"))

  private val Suffixes = Seq(".scala", ".js", ".swift", ".kt")

  /** A client's test source files, each as its path and its text. */
  private val sources: Map[String, Seq[(Path, String)]] =
    Trees.map { (client, trees) =>
      client -> Suffixes.flatMap(trees.files).distinct.map(path => path -> RepoFile.read(path.toString))
    }

  private case class Row(vector: String, cells: Map[String, String])

  private val rows: Seq[Row] =
    RepoFile.read("test/resources/display-vectors.tsv").linesIterator
      .filterNot(l => l.isBlank || l.startsWith("#")).map(_.split('\t').map(_.trim).toSeq).toSeq
      .map { cols =>
        withClue(s"a row of display-vectors.tsv has vector and three client cells: ${cols.mkString("|")}: ") { cols.size shouldBe 4 }
        Row(cols.head, Clients.zip(cols.tail).toMap)
      }

  private def isNotApplicable(cell: String) = cell.startsWith("n/a:")

  private def readerFiles(cell: String): Seq[String] = cell.split(',').map(_.trim).filter(_.nonEmpty).toSeq

  /** Source files of a client's test trees that LOAD `vector`. */
  private def readersIn(client: String, vector: String): Seq[String] =
    sources(client).collect { case (path, text) if loads(text, vector) => path.toString }

  private def vectorFiles: Seq[String] =
    RepoFile.filesUnder("test/resources").filter(f => f.endsWith(".json") && f.count(_ == '/') == 2).map(_.split('/').last).sorted

  private val sample = "rating-score.json"

  "a load of a vector" should "count the loader call and the resource path of each client" in {
    loads(s"""let v = try SharedVectors.load("$sample", as: Vectors.self)""", sample) shouldBe true
    loads(s"""it.resolve("test/resources/$sample")""", sample) shouldBe true
    loads(s"""RepoFile.locate("test/resources/$sample")""", sample) shouldBe true
  }

  it should "not count a line comment, a doc comment or a block comment that names the vector" in {
    loads(s"""// reads "$sample"\nval x = 1""", sample) shouldBe false
    loads(s"""/// held to `test/resources/$sample`, "$sample"\nval x = 1""", sample) shouldBe false
    loads(s"""/** the "$sample" vectors\n * "test/resources/$sample" */\nval x = 1""", sample) shouldBe false
  }

  it should "not count a test title or another file that merely contains the name" in {
    loads(s""""the pill" should "read as $sample says" in {}""", sample) shouldBe false
    loads("""SharedVectors.load("other-rating-score.json")""", sample) shouldBe false
  }

  "every vector a client's tests read" should "have a row in display-vectors.tsv" in {
    val named = Clients.flatMap(client => vectorFiles.filter(v => readersIn(client, v).nonEmpty)).toSet
    (named -- rows.map(_.vector)) shouldBe empty
  }

  "every row" should "name a vector that exists" in {
    (rows.map(_.vector).toSet -- vectorFiles) shouldBe empty
  }

  for row <- rows; client <- Clients do {
    val cell = row.cells(client)
    if isNotApplicable(cell) then {
      s"${row.vector}'s $client cell" should "say why the client does not read it, and no test of the client does" in {
        withClue(s"${row.vector} for $client: n/a needs a reason of three words or more: ") {
          cell.stripPrefix("n/a:").trim.split("\\s+").length should be >= 3
        }
        readersIn(client, row.vector) shouldBe empty
      }
    } else {
      s"${row.vector}'s $client cell" should "list reader files in the client's trees that load the vector" in {
        val files = readerFiles(cell)
        files should not be empty
        for file <- files do {
          withClue(s"$file of $client: ") {
            sources(client).find(entry => entry._1.toString == file || entry._1.toString.endsWith("/" + file)).map(_._2) match {
              case Some(text) => loads(text, row.vector) shouldBe true
              case None       => fail(s"$file is no test source of $client")
            }
          }
        }
      }
    }
  }
}

object DisplayVectorsReadSpec {
  private val BlockComments = "(?s)/\\*.*?\\*/".r
  private val LineComments  = "(?m)(?<!:)//.*$".r

  /** `text` with its block and line comments removed (every client language here uses `/* */` and `//`). */
  def withoutComments(text: String): String = LineComments.replaceAllIn(BlockComments.replaceAllIn(text, ""), "")

  /** Whether `text` LOADS `vector`: its file name ends a string literal (`"x.json"`, `"test/resources/x.json"`),
   *  the form every client's loader call and resource path takes. A comment or a test title naming it is no load. */
  def loads(text: String, vector: String): Boolean =
    ("\"([^\"\\n]*/)?" + java.util.regex.Pattern.quote(vector) + "\"").r.findFirstIn(withoutComments(text)).isDefined
}
