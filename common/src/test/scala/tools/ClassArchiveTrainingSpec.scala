package tools

import java.util.concurrent.atomic.AtomicBoolean
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.Files
import java.util.jar.{JarEntry, JarOutputStream}
import scala.util.Using

object ClassArchiveTrainingSpec {
  val tripped = new AtomicBoolean(false)
  object Tripwire { tripped.set(true) }
}

class ClassArchiveTrainingSpec extends AnyFlatSpec with Matchers {
  import ClassArchiveTrainingSpec.*

  "The class archive training" should "name every class a jar carries, and nothing else" in {
    val jar = TempDirectories.createFile("training", ".jar")
    Using.resource(new JarOutputStream(Files.newOutputStream(jar))) { out =>
      Seq("a/B.class", "a/B$C.class", "module-info.class", "META-INF/versions/21/a/B.class", "a/notes.txt")
        .foreach { name => out.putNextEntry(new JarEntry(name)); out.closeEntry() }
    }
    ClassArchiveTraining.classNames(jar) should contain theSameElementsAs Seq("a.B", "a.B$C")
  }

  it should "load a class without running its initialiser, and count what cannot load instead of failing" in {
    val loaded = ClassArchiveTraining.load(
      Seq(classOf[ClassArchiveTrainingSpec].getName + "$Tripwire$", "no.such.Klass"), getClass.getClassLoader)
    loaded shouldBe ClassArchiveTraining.Loaded(classes = 1, failed = 1)
    tripped.get shouldBe false
  }

  it should "read a class list's names, skipping its comments and blank lines" in {
    ClassArchiveTraining.classList("# generated\n\na.B\n  a.B$C  \n# note\n") shouldBe Seq("a.B", "a.B$C")
  }

  /** A launcher whose classpath carries a class list trains on the classes production loads; one
   *  without (the web) still trains on every class its jars carry. */
  it should "train on the class list when the classpath carries one, and on every jar's classes otherwise" in {
    val jar = TempDirectories.createFile("training", ".jar")
    Using.resource(new JarOutputStream(Files.newOutputStream(jar))) { out =>
      Seq("a/B.class", "a/C.class").foreach { name => out.putNextEntry(new JarEntry(name)); out.closeEntry() }
    }
    ClassArchiveTraining.trainingNames(Seq(jar), Some("x.Listed\n")) shouldBe Seq("x.Listed")
    ClassArchiveTraining.trainingNames(Seq(jar), None) should contain theSameElementsAs Seq("a.B", "a.C")
  }

  /** The scrapers are where one country's classes differ and no heap dump may have seen them yet, so
   *  a class list never has to name them: every scraper class a jar carries trains beside the list's. */
  it should "add every scraper class a jar carries to the class list's, once each" in {
    val jar = TempDirectories.createFile("training", ".jar")
    Using.resource(new JarOutputStream(Files.newOutputStream(jar))) { out =>
      Seq("services/cinemas/pl/NewClient.class", "services/cinemas/pl/NewClient$$anon$1.class", "services/movies/Other.class")
        .foreach { name => out.putNextEntry(new JarEntry(name)); out.closeEntry() }
    }
    ClassArchiveTraining.trainingNames(Seq(jar), Some("x.Listed\nservices.cinemas.pl.NewClient\n")) shouldBe
      Seq("x.Listed", "services.cinemas.pl.NewClient", "services.cinemas.pl.NewClient$$anon$1")
  }

  it should "train on a lib directory's jars, counting the classes it loaded and those it could not" in {
    val lib = TempDirectories.create("training-lib")
    val jar = lib.resolve("app.jar")
    Using.resource(new JarOutputStream(Files.newOutputStream(jar))) { out =>
      Seq("tools/ClassArchiveTraining.class", "no/such/Klass.class")
        .foreach { name => out.putNextEntry(new JarEntry(name)); out.closeEntry() }
    }
    Files.writeString(lib.resolve("notes.txt"), "not a jar")
    Files.createDirectory(lib.resolve("nested.jar"))
    val printed = new java.io.ByteArrayOutputStream
    Console.withOut(printed)(ClassArchiveTraining.main(Array(lib.toString)))
    printed.toString.trim shouldBe "class archive training: loaded 1 class(es) from 1 jar(s), 1 not loadable"
  }

  it should "refuse to start without the lib directory" in {
    the[RuntimeException] thrownBy ClassArchiveTraining.main(Array.empty) should have message
      "usage: ClassArchiveTraining <lib directory>"
  }
}
