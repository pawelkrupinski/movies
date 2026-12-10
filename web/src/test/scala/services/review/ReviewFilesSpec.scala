package services.review

import java.nio.charset.StandardCharsets
import java.nio.file.Files

import scala.jdk.CollectionConverters.*

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The review pages' file reads: an absent file is an empty one, and a file's lines are the lines `Files.readAllLines`
 *  gives, every line ending alike. */
class ReviewFilesSpec extends AnyFlatSpec with Matchers with tools.ScratchDirectories {

  "a review file" should "read as none when it is not there" in {
    val absent = tempDirectory("review-files").resolve("identity-review-candidates.tsv")
    ReviewFiles.text(absent) shouldBe None
    ReviewFiles.lines(absent) shouldBe Nil
  }

  it should "read its lines as Files.readAllLines does, whatever ends them, and its text whole" in {
    val file = tempDirectory("review-files").resolve("cards.md")
    val text = "# a comment\r\nde\tKiKuBi\tRose\n\n## de · «Rose» → tmdb:846864 Rose\rlast"
    Files.writeString(file, text, StandardCharsets.UTF_8)
    ReviewFiles.text(file) shouldBe Some(text)
    ReviewFiles.lines(file) shouldBe Files.readAllLines(file, StandardCharsets.UTF_8).asScala.toSeq
  }
}
