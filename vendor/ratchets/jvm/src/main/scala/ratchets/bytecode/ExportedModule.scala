package ratchets.bytecode

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** One module's compiler record, as the build's `ratchetsExport` (sbt/RatchetsExport.scala) wrote it: what the
  * bytecode measures read instead of Zinc's own types, which differ between sbt 1 and sbt 2. Source paths are relative
  * to the build root when the source lies under it, else absolute; class files and class directories are absolute paths.
  */
final case class ExportedModule(
    module: String,
    classDirectories: Seq[String],
    classes: Seq[(String, String)], // source path -> a class (source name) it defines
    products: Seq[(String, String)], // source path -> a class file compiled from it
    binaries: Seq[(String, String)], // class source name -> its binary name
    internalDependencies: Seq[(String, String)], // class -> class of this module it depends on (source names)
    externalDependencies: Seq[(String, String)], // class -> class of another module (binary name) it depends on
    abstractClasses: Set[String], // classes whose recorded API is a trait or abstract
    usedNames: Seq[(String, String)] // class -> a name it uses
) {

  /** In the export's (Zinc's) source order. */
  lazy val classesBySource: Seq[(String, Seq[String])] = {
    val bySource = ExportedModule.grouped(classes)
    classes.map(_._1).distinct.map(s => s -> bySource(s))
  }
  lazy val productsBySource: Map[String, Seq[String]] = ExportedModule.grouped(products)
  lazy val binariesOf: Map[String, Seq[String]] = ExportedModule.grouped(binaries)

  /** Every class -> class dependency, an external one's target mapped from its binary name to its source name
    * (`sourceNameOf`) when the export knows the class, else left as it is.
    */
  private[bytecode] def dependencies(sourceNameOf: Map[String, String]): Seq[(String, String)] =
    internalDependencies ++ externalDependencies.map { case (from, to) => from -> sourceNameOf.getOrElse(to, to) }
}

object ExportedModule {

  /** The first line of every export; [[read]] refuses any other. The sbt side writes the same line. */
  val Format: String = "ratchets-export\t1"

  private val TwoColumns = Set("module", "class-directory", "abstract")
  private val Known = TwoColumns ++ Set("class", "product", "binary", "internal", "external", "uses")

  private def grouped(pairs: Seq[(String, String)]): Map[String, Seq[String]] =
    pairs.groupBy(_._1).map { case (k, v) => k -> v.map(_._2) }

  /** The export at `file`; refuses (IllegalStateException) a file of another format or a malformed row. */
  def read(file: Path): ExportedModule = {
    val lines = Files.readAllLines(file, StandardCharsets.UTF_8).asScala.toSeq
    if (!lines.headOption.contains(Format))
      throw new IllegalStateException(s"$file: not a $Format file (first line ${lines.headOption.getOrElse("<empty>")})")
    val rows = lines.drop(1).map(_.split("\t", -1).toSeq)
    rows
      .find(r => !r.headOption.exists(Known) || r.size != (if (r.headOption.exists(TwoColumns)) 2 else 3))
      .foreach(r => throw new IllegalStateException(s"$file: malformed row ${r.mkString("\t")}"))
    def pairs(kind: String): Seq[(String, String)] = rows.collect { case Seq(`kind`, a, b) => a -> b }
    def singles(kind: String): Seq[String] = rows.collect { case Seq(`kind`, a) => a }
    val module = singles("module") match {
      case Seq(m) => m
      case other  => throw new IllegalStateException(s"$file: expected one module row, got ${other.size}")
    }
    ExportedModule(
      module,
      singles("class-directory"),
      pairs("class"),
      pairs("product"),
      pairs("binary"),
      pairs("internal"),
      pairs("external"),
      singles("abstract").toSet,
      pairs("uses"))
  }
}
