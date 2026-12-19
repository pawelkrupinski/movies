package pl.kinowo.net

import okhttp3.Request

/** How a reply's status code reads to a client. */
enum class HttpOutcome {
    /** A 2xx: the body is the answer. */
    Ok,

    /** A 304: the validators the caller sent still hold, there is no body. */
    NotModified,

    /** A status the caller named as a permanent refusal: resending changes nothing. */
    Refused,

    /** Anything else: the caller throws, a retry may land. */
    Failed,
}

/** The decisions of an HTTP exchange, apart from the call itself: which conditional-GET validators to send and what
 *  a reply's status means. Every client reads them here, so the transport methods only send and dispatch. */
object HttpExchange {
    /** The validators of a conditional GET. An ETag, when present, is authoritative over `If-Modified-Since`
     *  (RFC 7232 section 3.3: only the ETag reflects the one resource), so the date goes only when there is no ETag. */
    fun validatorHeaders(etag: String? = null, lastModified: String? = null): Map<String, String> = when {
        etag != null -> mapOf("If-None-Match" to etag)
        lastModified != null -> mapOf("If-Modified-Since" to lastModified)
        else -> emptyMap()
    }

    /** [code] as the client reads it; [refusals] are the codes this call treats as permanent. */
    fun outcomeOf(code: Int, refusals: Set<Int> = emptySet()): HttpOutcome = when {
        code == 304 -> HttpOutcome.NotModified
        code in 200..299 -> HttpOutcome.Ok
        code in refusals -> HttpOutcome.Refused
        else -> HttpOutcome.Failed
    }
}

/** This request with the conditional-GET validators the caller holds ([HttpExchange.validatorHeaders]). */
fun Request.Builder.validated(etag: String? = null, lastModified: String? = null): Request.Builder = apply {
    HttpExchange.validatorHeaders(etag, lastModified).forEach { (name, value) -> header(name, value) }
}
