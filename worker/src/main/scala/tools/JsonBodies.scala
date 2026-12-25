package tools

import com.github.benmanes.caffeine.cache.Cache
import play.api.libs.json.{JsResult, JsResultException, JsSuccess, JsValue, Json, Reads}

import java.util.concurrent.ConcurrentHashMap
import scala.reflect.ClassTag

/**
 * JSON response bodies, each parsed once where two readers read the same body: the identity store's normalizing
 * fetch reads a TMDB response to file it (`ReplyTap`), then hands the very same `String` to the client
 * that asked, which read it again. A film record's two responses carry its whole cast and crew, and parsing each
 * twice was a quarter of a US take-up's CPU (JFR; the parse is ~90% of reading a film body, its decode into a wire
 * class the rest). Readers ask for the wire class they read ([[decoded]]); the first reader may decode the classes its
 * successors will read from the same parse ([[decodedAlongside]]). Decoded values are held under the body `String`
 * INSTANCE (weak keys compare by identity, never by content, and let the values go with their body) and the next reader
 * of one takes it, once, which clears the body's entry. This instance, wired into both by the composition root, holds
 * them between the readers.
 *
 * Open for one subclass, the archive replay's `SharedJsonBodies`, which decodes each body once for
 * every pass of an order-independence replay; production wires this class as it is.
 */
open class JsonBodies {
  private val held: Cache[String, ConcurrentHashMap[Class[?], Any]] =
    BoundedCache.ofSize(JsonBodies.MaxHeld).weakKeys().build[String, ConcurrentHashMap[Class[?], Any]]()

  /** `body` decoded as `A`: the value a reader of the same body left, else the body parsed and decoded. */
  final def decoded[A](body: String)(using reads: Reads[A], kind: ClassTag[A]): A = decodedAlongside[A](body, Nil)

  /** [[decoded]], and on a parse also the `alongside` classes decoded from it and left for the readers of this body to take:
   *  a class that fails to decode is left out, its reader decoding (and failing) for itself. */
  def decodedAlongside[A](body: String, alongside: Seq[JsonBodies.View[?]])(using reads: Reads[A], kind: ClassTag[A]): A = {
    val left = Option(held.getIfPresent(body)).flatMap(a => Option(a.get(kind.runtimeClass))).flatMap(kind.unapply)
    left.fold {
      val (own, others) = Json.parse(body).as[(JsResult[A], Seq[(JsonBodies.View[?], JsResult[Any])])](using
        Reads(js => JsSuccess((reads.reads(js), alongside.map(view => view -> view.decode(js))))))
      val value = own.fold(errors => throw JsResultException(errors), identity)
      val classes = held.get(body, _ => new ConcurrentHashMap[Class[?], Any]())
      classes.put(kind.runtimeClass, value)
      others.foreach { case (view, read) => read.foreach { decoded => classes.put(view.kind.runtimeClass, decoded); () } }
      value
    } { taken => held.invalidate(body); taken }
  }

  /** Whether decoded values are held that no reader has taken. */
  def retained: Boolean = held.asMap.values.stream.anyMatch(!_.isEmpty)
}

object JsonBodies {
  /** Bodies held at once, taken or not: far above the readers in flight, a bound for a body no reader ever takes. */
  val MaxHeld: Long = 1024

  /** A class a body is decoded as: its tag and its `Reads`. */
  final case class View[A](kind: ClassTag[A], reads: Reads[A]) {
    def decode(js: JsValue): JsResult[Any] = reads.reads(js)
  }

  object View {
    def of[A](using reads: Reads[A], kind: ClassTag[A]): View[A] = View(kind, reads)
  }
}
