package services.cinemas

import play.api.libs.json.*

/** Recorded bodies and their one-value mutations, for the equivalence proofs of the wire rewrites. */
object WireMutations {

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

  /** Up to about `wanted` of `body`'s mutations, evenly spaced, drawn lazily: one pass counts them, one pass keeps every stride-th, so no mutation is ever held. */
  def sampled(body: String, wanted: Int = 400): Iterator[String] = {
    val parsed = Json.parse(body)
    val stride = math.max(1, mutations(parsed).size / wanted)
    mutations(parsed).zipWithIndex.collect { case (m, i) if i % stride == 0 => Json.stringify(m) }
  }
}
