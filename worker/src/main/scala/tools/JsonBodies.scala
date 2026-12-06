package tools

import com.github.benmanes.caffeine.cache.Cache
import play.api.libs.json.{JsValue, Json}

/**
 * JSON response bodies, each parsed once where two readers parse the same body: the identity store's normalizing
 * fetch parses a TMDB response to file it (`NormalizingHttpFetch`), then hands the very same `String` to the client
 * that asked, which parsed it again. A film record's two responses carry its whole cast and crew, and parsing each
 * twice was a quarter of a US take-up's CPU (JFR). A body's parse is held under that `String` INSTANCE (weak keys
 * compare by identity, never by content, and let the parse go with its body) and handed back to the next parse of
 * it, once; the readers share it by sharing this instance, which the composition root wires into both.
 *
 * Open for one subclass, the archive replay's `SharedJsonBodies`, which parses each body once for
 * every pass of an order-independence replay; production wires this class as it is.
 */
open class JsonBodies {
  private val held: Cache[String, JsValue] = BoundedCache.ofSize(JsonBodies.MaxHeld).weakKeys().build[String, JsValue]()

  def parse(body: String): JsValue = {
    val handedOver = held.asMap.remove(body)
    if (handedOver != null) handedOver
    else {
      val parsed = Json.parse(body)
      held.put(body, parsed)
      parsed
    }
  }

  /** Whether a parse is held that no reader has taken. */
  def retained: Boolean = !held.asMap.isEmpty
}

object JsonBodies {
  /** Parses held at once, taken or not: far above the readers in flight, a bound for a body no reader ever takes. */
  val MaxHeld: Long = 1024
}
