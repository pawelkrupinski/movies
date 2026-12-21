package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The display rules the web, iOS and Android all implement are each held by ONE vector file of `test/resources/`
 *  that every client's tests read (the owner, 2026-11-22: a display change goes to all three clients in the same
 *  change). `test/resources/display-vectors.tsv` names, per vector, the reader file(s) of each client, or `n/a: <why>`
 *  for a client without the rule. This holds the table to the trees: a listed reader that does not name its vector,
 *  a vector a client's tests read with no row (or a row saying `n/a` for a client that reads it), and a vector one
 *  client reads alone without saying why, all fail -- so a new vector read by only some clients cannot land. */
class DisplayVectorsReadSpec extends AnyFlatSpec with Matchers {

  private val Clients = Seq("web", "ios", "android")

  /** Each client's test trees. The web's include `testkit`, which holds the sync contract's Scala loader. */
  private val Trees = Map(
    "web"     -> Seq("web/src/test", "web/src/page", "testkit/src/main"),
    "ios"     -> Seq("ios/Tests"),
    "android" -> Seq("android/app/src/test"))

  private val Sources = Set("scala", "js", "swift", "kt")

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

  /** Source files of a client's test trees that name `vector`. */
  private def readersIn(client: String, vector: String): Seq[String] =
    Trees(client).flatMap(RepoFile.filesUnder).filter(f => Sources(f.substring(f.lastIndexOf('.') + 1)))
      .filter(f => RepoFile.read(f).contains(vector))

  private def vectorFiles: Seq[String] =
    RepoFile.filesUnder("test/resources").filter(f => f.endsWith(".json") && f.count(_ == '/') == 2).map(_.split('/').last).sorted

  "every vector a client's tests read" should "have a row in display-vectors.tsv" in {
    val named = Clients.flatMap(client => vectorFiles.filter(v => readersIn(client, v).nonEmpty)).toSet
    (named -- rows.map(_.vector)) shouldBe empty
  }

  "every row" should "name a vector that exists" in {
    (rows.map(_.vector).toSet -- vectorFiles) shouldBe empty
  }

  for (row <- rows; client <- Clients) {
    val cell = row.cells(client)
    if (isNotApplicable(cell)) {
      s"${row.vector}'s $client cell" should "say why the client does not read it, and no test of the client does" in {
        withClue(s"${row.vector} for $client: n/a needs a reason of three words or more: ") {
          cell.stripPrefix("n/a:").trim.split("\\s+").length should be >= 3
        }
        readersIn(client, row.vector) shouldBe empty
      }
    } else {
      s"${row.vector}'s $client cell" should "list reader files in the client's trees that name the vector" in {
        val files = readerFiles(cell)
        files should not be empty
        for (file <- files) {
          withClue(s"$file of $client: ") {
            Trees(client).exists(file.startsWith) shouldBe true
            RepoFile.read(file) should include(row.vector)
          }
        }
      }
    }
  }
}
