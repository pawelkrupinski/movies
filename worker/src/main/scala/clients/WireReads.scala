package clients

import play.api.libs.json.*

/**
 * The lenient field reads every wire DTO's `Reads` is built from. A response field that is absent, null or of an
 * unexpected type reads as "not there" (`None`, or an empty list), never as a failed decode: one odd field leaves its
 * own value unknown and the rest of the response intact, as a provider's drifting payload must.
 */
object WireReads {

  /** The field `name` as an `A`, `None` when it is absent, null or not an `A`. */
  def lenient[A: Reads](name: String): Reads[Option[A]] =
    (__ \ name).readNullable[A].orElse(Reads.pure(Option.empty[A]))

  /** The array field `name` as `A`s, empty when it is absent, null or not an array. */
  def lenientSeq[A: Reads](name: String): Reads[Seq[A]] =
    lenient[Seq[A]](name).map(_.getOrElse(Seq.empty))
}
