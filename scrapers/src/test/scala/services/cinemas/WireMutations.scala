package services.cinemas

import _root_.tools.JsonText
import play.api.libs.json.*

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** Recorded bodies and their one-value mutations, for the equivalence proofs of the wire rewrites. */
object WireMutations {

  def files(root: Path, accept: Path => Boolean = _ => true): Seq[Path] = {
    def recorded(p: Path) = { val name = p.getFileName.toString; name.endsWith(".json") || !name.contains(".") }
    val stream = Files.walk(root)
    try stream.iterator().asScala.filter(p => Files.isRegularFile(p) && recorded(p) && accept(p)).toVector.sorted finally stream.close()
  }

  private val Replacements: Seq[JsValue] = Seq(JsNull, JsNumber(7), JsNumber(0), JsString("tt1"), JsString("nm1"), JsString("Q5"), JsString("movie"),
    JsString("director"), JsString(" 12 "), Json.arr(), Json.obj("a" -> 1), JsTrue)

  /** `js` itself and every body made by replacing one value of it, at any depth, lazily. */
  def mutations(js: JsValue): Iterator[JsValue] = {
    def go(v: JsValue): Iterator[JsValue] = Replacements.iterator ++ (v match {
      case JsObject(fields) => fields.toSeq.iterator.flatMap { case (k, child) => go(child).map(m => JsObject(fields.toSeq.map(f => if (f._1 == k) k -> m else f))) }
      case JsArray(items)   => items.iterator.zipWithIndex.flatMap { case (child, i) => go(child).map(m => JsArray(items.updated(i, m))) }
      case _                => Iterator.empty
    })
    Iterator.single(js) ++ go(js)
  }

  /** Every body of `paths`, and its mutations: all of them for a small body, an evenly spaced [[Sampled]] of them for a large one
   *  (a megabyte-sized record's every mutation would hold gigabytes). */
  def corpusOf(paths: Seq[Path]): Seq[String] = corpusOfBodies(paths.map(Files.readString(_)))

  /** [[corpusOf]] of bodies already read (a recorded body cut down to a size its mutations fit the heap with, say). */
  def corpusOfBodies(bodies: Seq[String]): Seq[String] =
    bodies.flatMap { text =>
      val parsed = JsonText.parsed(text).toSeq
      val stride = parsed.map(js => math.max(1, mutations(js).size / Sampled)).headOption.getOrElse(1)
      parsed.flatMap(mutations(_).zipWithIndex.collect { case (m, i) if i % stride == 0 => Json.stringify(m) }) :+ text
    }

  private val Sampled = 400

  def reading(name: String)(f: => Any): String = s"$name ${Try(f).fold(e => s"threw ${e.getClass.getSimpleName}", _.toString)}"
}
