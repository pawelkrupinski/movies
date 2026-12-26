package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}

/** `TempDirectories` makes paths the JVM removes: [[TempDirectories.delete]] takes a tree whatever its permissions, and only a path made here. */
class TempDirectoriesSpec extends AnyFlatSpec with Matchers {

  "TempDirectories.delete" should "remove a tree with an unreadable, unwritable directory in it" in {
    val root   = TempDirectories.create("scratch-directories-locked")
    val locked = Files.createDirectories(root.resolve("a/locked"))
    Files.writeString(locked.resolve("f"), "x")
    Files.setPosixFilePermissions(locked, PosixFilePermissions.fromString("---------"))
    TempDirectories.delete(root)
    Files.exists(root) shouldBe false
  }

  it should "leave alone a path it did not make" in {
    val made  = TempDirectories.create("scratch-directories-owner")
    val other = Files.createDirectories(made.resolve("not-made-by-temp-directories"))
    TempDirectories.delete(other)
    Files.exists(other) shouldBe true
    TempDirectories.delete(made)
    Files.exists(made) shouldBe false
  }

  "TempDirectories.within" should "delete its directory when the body throws" in {
    var seen: Option[Path] = None
    an[IllegalStateException] should be thrownBy TempDirectories.within("scratch-directories-within") { dir =>
      seen = Some(dir)
      throw new IllegalStateException("boom")
    }
    seen.exists(Files.exists(_)) shouldBe false
  }

  "TempDirectories.create and createFile" should "make a fresh directory and a fresh file of the given name, each deleted by delete" in {
    val directory = TempDirectories.create("temp-directories-made-")
    val file      = TempDirectories.createFile("temp-directories-file-", ".txt")
    Files.isDirectory(directory) shouldBe true
    directory.getFileName.toString should startWith("temp-directories-made-")
    Files.isRegularFile(file) shouldBe true
    file.getFileName.toString should (startWith("temp-directories-file-") and endWith(".txt"))
    TempDirectories.delete(file)
    Files.exists(file) shouldBe false
    Files.exists(directory) shouldBe true
    TempDirectories.delete(directory)
    Files.exists(directory) shouldBe false
  }

  "TempDirectories.delete" should "remove a plain file, a nested tree and a symbolic link without following it" in {
    val root   = TempDirectories.create("temp-directories-tree-")
    val inside = Files.createDirectories(root.resolve("a/b"))
    Files.writeString(inside.resolve("f"), "x")
    val outside = TempDirectories.create("temp-directories-outside-")
    Files.writeString(outside.resolve("keep"), "x")
    Files.createSymbolicLink(root.resolve("link"), outside)
    TempDirectories.delete(root)
    Files.exists(root) shouldBe false
    Files.exists(outside.resolve("keep")) shouldBe true
    TempDirectories.delete(outside)
  }

  it should "remove a directory whose own permissions were taken away" in {
    val root = TempDirectories.create("temp-directories-sealed-")
    Files.setPosixFilePermissions(root, PosixFilePermissions.fromString("---------"))
    TempDirectories.delete(root)
    Files.exists(root) shouldBe false
  }

  it should "leave a path alone twice: the second delete of a made path finds it gone" in {
    val root = TempDirectories.create("temp-directories-twice-")
    TempDirectories.delete(root)
    TempDirectories.delete(root)
    Files.exists(root) shouldBe false
  }

  it should "remove a tree whose directory lacks any one of read, write and execute" in {
    Seq("-wx------", "r-x------", "rw-------", "r--------", "-w-------", "--x------", "---------").foreach { permissions =>
      val root   = TempDirectories.create("temp-directories-perm-")
      val locked = Files.createDirectories(root.resolve("locked/inner"))
      Files.writeString(locked.resolve("f"), "x")
      Files.writeString(locked.getParent.resolve("g"), "x")
      Files.setPosixFilePermissions(locked.getParent, PosixFilePermissions.fromString(permissions))
      TempDirectories.delete(root)
      withClue(s"[$permissions] ")(Files.exists(root) shouldBe false)
    }
  }
}
