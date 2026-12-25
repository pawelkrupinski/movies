package tools

/**
 * Who logs a GET's recoverable failure (a timeout, a lost connection, a server error) as the outcome of its call, as the
 * wire leaf ([[RealHttpFetch]]) is told when it is built: the leaf itself, or a [[RetryingHttpFetch]] above it, which
 * asks such a failure again and warns once if the call still fails ([[RetryWithBackoff]]). Under a retry the leaf keeps
 * each attempt's line at DEBUG: warned at every attempt as well, one broken page asked three times wrote six warnings,
 * and a call that recovered on its second try still wrote two. A POST is never retried, so it always warns at the leaf.
 */
enum GetFailures derives CanEqual {
  /** No retry above: the leaf warns (a residential-proxy leg, a tool's bare fetch, the web's). */
  case WarnedHere
  /** Built under a [[RetryingHttpFetch]] (`HttpWiring.pacedWire`): the retry warns once for the whole call. */
  case WarnedByRetryAbove
}
