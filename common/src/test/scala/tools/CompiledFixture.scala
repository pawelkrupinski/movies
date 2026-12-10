package tools

import kinowo.build.ClassReferences

import java.nio.file.{Files, Paths}
import scala.jdk.CollectionConverters.*

/** The class files of a coupling fixture package, compiled into this test configuration and read as [[ClassReferences]] reads them. */
object CompiledFixture {
  def of(pkg: String): Seq[ClassReferences.Compiled] = {
    val dir = Paths.get(getClass.getResource("/" + pkg.replace('.', '/')).toURI)
    Files.list(dir).iterator.asScala.toSeq.filter(_.toString.endsWith(".class")).map(p => ClassReferences.read(Files.readAllBytes(p)))
  }
}
