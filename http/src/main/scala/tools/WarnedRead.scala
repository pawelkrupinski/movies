package tools

import scala.util.control.NonFatal

import play.api.Logger

/** A read whose failure the caller handles by policy -- a store or cache answering as if nothing were held, a probe
 *  falling back -- made visible: the failure is logged at WARN (CLAUDE.md, "Log levels": a failure the code handles by
 *  policy) with what was being read, and the read answers none. The policy stays the caller's; only the silence goes. */
object WarnedRead {

  /** `read`'s value, or none when it failed -- logged at WARN as `what` failed, and why. */
  def option[A](logger: Logger, what: => String)(read: => A): Option[A] =
    try Some(read)
    catch {
      case NonFatal(e) =>
        logger.warn(s"$what failed, handled as nothing read: ${e.getMessage}", e)
        None
    }
}
