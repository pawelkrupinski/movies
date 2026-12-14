package services.cinemas.proof

import play.api.libs.json.*

/** One-value mutations of recorded bodies, for an equivalence proof: each key the reader reads, found anywhere in a body,
 *  removed, nulled, or replaced by a value of another type, in every place it occurs at once; plus bodies of other shapes.
 *  A mutation is a small descriptor, its body built when read, so a large corpus never sits in the 512 MB test fork's heap. */
final class JsonMutations(bodies: Seq[String], keys: Seq[String]) {
  import JsonMutations.*

  /** Which body, which key (none: the body whole or replaced outright), which replacement (-1: key removed). */
  final case class Variant(body: Int, key: Option[String], odd: Int) {
    override def toString: String = s"body $body ${key.getOrElse("<root>")} #$odd"
  }

  private val parsed = bodies.map(Json.parse)

  val all: Seq[Variant] =
    bodies.indices.flatMap { i =>
      Variant(i, None, -1) +: (OtherShapes.indices.map(Variant(i, None, _)) ++
        keys.flatMap(key => (-1 until Oddities.size).map(Variant(i, Some(key), _))))
    }

  def text(variant: Variant): String = variant match {
    case Variant(i, None, -1)   => bodies(i)
    case Variant(_, None, odd)  => OtherShapes(odd)
    case Variant(i, Some(key), odd) => Json.stringify(replaced(parsed(i), key, Option.when(odd >= 0)(Oddities(odd))))
  }
}

object JsonMutations {
  private val Oddities    = Seq(JsNull, JsNumber(7), JsString(""), JsString("x"), JsBoolean(true), Json.arr(), Json.obj(), Json.arr(JsNull, 1))
  private val OtherShapes = Seq("3", "[]", "{}", "null", "\"x\"", "[1,\"a\",null,{}]")

  private def replaced(js: JsValue, key: String, odd: Option[JsValue]): JsValue = js match {
    case JsObject(fields) =>
      JsObject(fields.toSeq.flatMap { (k, v) =>
        if (k == key) odd.map(k -> _) else Some(k -> replaced(v, key, odd))
      })
    case JsArray(items) => JsArray(items.map(replaced(_, key, odd)))
    case other          => other
  }
}
