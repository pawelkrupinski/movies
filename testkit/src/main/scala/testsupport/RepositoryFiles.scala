package testsupport

import tools.LibraryEquality.given

import java.io.IOException
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{FileVisitResult, Files, NoSuchFileException, Path, SimpleFileVisitor}

/** The one way test code walks a tree that holds build output, the whole repository above all ([[SourceTrees]] walks a
 *  module's `src/`).
 *
 *  `Files.walk` filtered afterwards still reads everything inside `target`, where the build running beside the spec works: Zinc moves
 *  `test-classes` to `test-classes.bak` and deletes it, and the walk fails on an entry gone between listing and reading it
 *  (Main #4318). So nothing inside a skipped directory is read, and an entry that vanishes elsewhere is passed over. */
object RepositoryFiles {

  /** Directories by name that hold no source of this checkout: build output, installed packages, git and other worktrees. */
  val Generated: Set[String] = Set(".git", ".claude", "target", "node_modules")

  /** Every regular file under `root` that `wanted` picks, sorted, but those inside a directory named in `skipped`. */
  def under(root: Path, skipped: Set[String] = Generated)(wanted: Path => Boolean): Seq[Path] = {
    val found = Seq.newBuilder[Path]
    Files.walkFileTree(root, new SimpleFileVisitor[Path] {
      override def preVisitDirectory(directory: Path, attributes: BasicFileAttributes): FileVisitResult =
        if directory != root && skipped(directory.getFileName.toString) then FileVisitResult.SKIP_SUBTREE
        else FileVisitResult.CONTINUE
      override def visitFile(file: Path, attributes: BasicFileAttributes): FileVisitResult = {
        if attributes.isRegularFile && wanted(file) then found += file
        FileVisitResult.CONTINUE
      }
      override def visitFileFailed(file: Path, failure: IOException): FileVisitResult = failure match {
        case _: NoSuchFileException => FileVisitResult.CONTINUE
        case _                      => super.visitFileFailed(file, failure)
      }
    })
    found.result().sortBy(_.toString)
  }
}
