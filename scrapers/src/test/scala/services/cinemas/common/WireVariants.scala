package services.cinemas.common

import play.api.libs.json.*

/** One-value variants of a recorded JSON body, for the wire specs' equivalence proofs. */
object WireVariants {

  /** Values a field can oddly hold: null, a number, blank and padded strings, an empty, a mixed and a stray array, an object, a boolean. */
  val Oddities: Seq[JsValue] =
    Seq(JsNull, JsNumber(7), JsString(""), JsString(" x "), Json.arr(), Json.obj(), Json.arr(JsNull, "y", 1), JsBoolean(true))

  /** `js` with every `key` of any object replaced by `odd`, or removed. */
  def alter(js: JsValue, key: String, odd: Option[JsValue]): JsValue = js match {
    case JsObject(fields) => JsObject(fields.toSeq.flatMap { (k, v) => if (k == key) odd.map(k -> _) else Some(k -> alter(v, key, odd)) })
    case JsArray(items)   => JsArray(items.map(alter(_, key, odd)))
    case other            => other
  }

  /** Every variant of `js` on each of `keys`: the key removed, then set to each of [[Oddities]]. */
  def variants(js: JsValue, keys: Seq[String]): Seq[JsValue] =
    keys.flatMap(key => (None +: Oddities.map(Some(_))).map(alter(js, key, _)))
}
