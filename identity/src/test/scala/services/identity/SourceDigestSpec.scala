package services.identity

import kinowo.build.SourceDigest
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** What the rules and venue slot versions digest of a Scala source (`project/SourceDigest.scala`): its code, without
 *  the comments and spare whitespace no compiler reads — and never a byte of a literal, an indentation, or a line end
 *  or blank line the parser could read differently. */
class SourceDigestSpec extends AnyFlatSpec with Matchers {

  private def code(source: String) = SourceDigest.code(source)
  private val q3 = "\"\"\""

  "a Scala source's code" should "drop line comments and trailing whitespace" in {
    thePoint {
      code("val x = 1 // one\nval y = 2   \n") shouldBe "val x = 1\nval y = 2\n"
    }
  }

  it should "drop a line only a comment held, without leaving a blank line there" in {
    thePoint {
      code("val x = 1\n  // about y\nval y = 2\n") shouldBe "val x = 1\nval y = 2\n"
      code("val x = 1\n  /* about\n     y */\nval y = 2\n") shouldBe "val x = 1\nval y = 2\n"
    }
  }

  it should "drop Scaladoc" in {
    thePoint {
      code("  /** The answer.\n   *  @return 42 */\n  def f: Int = 42\n") shouldBe "  def f: Int = 42\n"
    }
  }

  it should "drop nested block comments whole" in {
    thePoint {
      code("val x = /* a /* b */ still comment */ 1\n") shouldBe "val x =   1\n"
      code("/* a /* b */ c */ val x = 1\n") shouldBe "                  val x = 1\n"
    }
  }

  it should "keep a run of blank lines as one blank line, and add none where there was none" in {
    thePoint {
      code("def f = 1\n\n\n\ndef g = 2\n") shouldBe "def f = 1\n\ndef g = 2\n"
      code("\n\nfoo\n\n  \n{ x }\n\n") shouldBe "foo\n\n{ x }\n\n"
      code("foo\n// c\n{ x }\n") shouldBe "foo\n{ x }\n"
    }
  }

  it should "keep the indentation, and a token's column after a comment before it" in {
    thePoint {
      code("  if a then\n\tb\n") shouldBe "  if a then\n\tb\n"
      code("  /* c */ x\n") shouldBe "          x\n"
      code("f /* a\n  b */ x\n") shouldBe "f\n       x\n"
    }
  }

  it should "keep comment markers inside string literals" in {
    thePoint {
      code("val u = \"http://x/*y*/\" // c\n") shouldBe "val u = \"http://x/*y*/\"\n"
      code("val e = \"a\\\"//b\"\n") shouldBe "val e = \"a\\\"//b\"\n"
    }
  }

  it should "keep a triple-quoted string exactly, its comment markers, trailing whitespace and blank lines too" in {
    val literal = s"${q3}a // b  \n\n  /* c */ \n\"d\"\"$q3"
    thePoint {
      code(s"val t = $literal // e\n") shouldBe s"val t = $literal\n"
    }
  }

  it should "keep interpolations exactly, their splices and escaped dollars and quotes" in {
    val s1 = "s\"//${x /* y */ + \"//\"}$$/*\""
    code(s"val i = $s1 // z\n") shouldBe s"val i = $s1\n"
    val s2 = "s\"$\"//\""
    code(s"val j = $s2\n") shouldBe s"val j = $s2\n"
    val s3 = s"f${q3}// ${"$"}{ s\"}\" + 1 } /*$q3"
    thePoint {
      code(s"val k = $s3 // w\n") shouldBe s"val k = $s3\n"
    }
  }

  it should "keep character literals and backquoted names that look like comment markers" in {
    thePoint {
      code("val c = '/' // d\nval q = '\"'\nval a = '\\''\n") shouldBe "val c = '/'\nval q = '\"'\nval a = '\\''\n"
      code("val `a//b` = 1 // c\n") shouldBe "val `a//b` = 1\n"
      code("val x = '{ y } // c\n") shouldBe "val x = '{ y }\n"
    }
  }

  it should "leave a source it cannot lex as it is" in {
    thePoint {
      code("val s = \"open // not closed\n") shouldBe "val s = \"open // not closed\n"
      code("/* never closed\nval x = 1\n") shouldBe "/* never closed\nval x = 1\n"
    }
  }

  "the digest" should "not move on a comment-only or whitespace-only edit to a Scala source" in {
    val before = Map("common/src/main/scala/A.scala" -> "object A {\n  val x = 1\n\n  val y = 2\n}\n")
    val after  = Map("common/src/main/scala/A.scala" -> "/** A. */\nobject A {   \n  val x = 1 // one\n\n  /* two */\n\n  val y = 2\n}\n")
    thePoint {
      digest(after) shouldBe digest(before)
    }
  }

  it should "move on a code edit, and on any edit to a file that is not Scala" in {
    val before = Map("common/src/main/scala/A.scala" -> "object A { val x = 1 }\n", "common/src/main/resources/a.json" -> "{\"a\": 1}")
    thePoint {
      digest(before + ("common/src/main/scala/A.scala" -> "object A { val x = 2 }\n")) should not be digest(before)
      digest(before + ("common/src/main/scala/A.scala" -> "object A { val x = \"1 // 2\" }\n")) should not be digest(before + ("common/src/main/scala/A.scala" -> "object A { val x = \"1\" }\n"))
      digest(before + ("common/src/main/resources/a.json" -> "{\"a\": 1} ")) should not be digest(before)
    }
  }

  it should "not move when a source or resource moves to another module, its package kept, and move on a code edit there" in {
    val before = Map("common/src/main/scala/tools/Stopwatch.scala" -> "package tools\nobject Stopwatch { val x = 1 }\n",
      "identity/src/main/scala/services/identity/R.scala" -> "package services.identity\nobject R\n",
      "common/src/main/resources/title-words.tsv" -> "a\tb\n")
    val moved = Map("base/src/main/scala/tools/Stopwatch.scala" -> before("common/src/main/scala/tools/Stopwatch.scala"),
      "identity/src/main/scala/services/identity/R.scala" -> before("identity/src/main/scala/services/identity/R.scala"),
      "base/src/main/resources/title-words.tsv" -> before("common/src/main/resources/title-words.tsv"))
    thePoint {
      digest(moved) shouldBe digest(before)
      digest(moved + ("base/src/main/scala/tools/Stopwatch.scala" -> "package tools\nobject Stopwatch { val x = 2 }\n")) should not be digest(before)
      // a package change is a change to what the class path holds
      digest(moved - "base/src/main/scala/tools/Stopwatch.scala" + ("base/src/main/scala/other/Stopwatch.scala" ->
        before("common/src/main/scala/tools/Stopwatch.scala"))) should not be digest(before)
    }
  }

  it should "refuse two paths the class path would hold at one place" in {
    thePoint {
      an[IllegalArgumentException] should be thrownBy digest(Map("common/src/main/scala/tools/A.scala" -> "object A\n", "http/src/main/scala/tools/A.scala" -> "object A\n"))
    }
  }

  it should "key a module's main tree by its class-path place and any other path as it is" in {
    thePoint {
      SourceDigest.key("common/src/main/scala/tools/Stopwatch.scala") shouldBe "scala/tools/Stopwatch.scala"
      SourceDigest.key("identity/src/main/resources/identity-weights.json") shouldBe "resources/identity-weights.json"
      SourceDigest.key("worker/src/test/scala/X.scala") shouldBe "worker/src/test/scala/X.scala"
      SourceDigest.key("test/resources/fixtures/identity-judgements.tsv") shouldBe "test/resources/fixtures/identity-judgements.tsv"
    }
  }

  it should "read a tracked symlink as git stores it, its target, even one naming a directory" in {
    tools.TempDirectories.within("source-digest") { repo =>
      java.nio.file.Files.createDirectories(repo.resolve("generations/one"))
      java.nio.file.Files.createSymbolicLink(repo.resolve("current"), java.nio.file.Paths.get("generations/one"))
      java.nio.file.Files.write(repo.resolve("plain.txt"), "text".getBytes("UTF-8"))
      thePoint {
        new String(SourceDigest.tracked(repo.toFile)("current"), "UTF-8") shouldBe "generations/one"
        new String(SourceDigest.tracked(repo.toFile)("plain.txt"), "UTF-8") shouldBe "text"
      }
    }
  }

  private def digest(files: Map[String, String]): String =
    SourceDigest.of(files.keys.toSeq.sorted, path => files(path).getBytes("UTF-8"))
}
