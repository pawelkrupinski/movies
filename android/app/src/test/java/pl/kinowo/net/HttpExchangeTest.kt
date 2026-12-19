package pl.kinowo.net

import org.junit.Assert.assertEquals
import okhttp3.Request
import org.junit.Test

/** The pure decisions every client reads before it sends and after it hears back. */
class HttpExchangeTest {

    @Test
    fun anEtagIsAuthoritativeOverTheDate() {
        assertEquals(
            mapOf("If-None-Match" to "\"v1\""),
            HttpExchange.validatorHeaders(etag = "\"v1\"", lastModified = "Mon, 01 Jan 2026 00:00:00 GMT"),
        )
    }

    @Test
    fun theDateGoesOnlyWhenThereIsNoEtag() {
        assertEquals(
            mapOf("If-Modified-Since" to "Mon, 01 Jan 2026 00:00:00 GMT"),
            HttpExchange.validatorHeaders(lastModified = "Mon, 01 Jan 2026 00:00:00 GMT"),
        )
    }

    @Test
    fun noValidatorsSendNoHeader() {
        assertEquals(emptyMap<String, String>(), HttpExchange.validatorHeaders())
    }

    @Test
    fun statusesReadAsTheirOutcome() {
        val refusals = setOf(400, 413)
        val read = listOf(200, 204, 304, 400, 403, 413, 500).associateWith { HttpExchange.outcomeOf(it, refusals) }
        assertEquals(
            mapOf(
                200 to HttpOutcome.Ok, 204 to HttpOutcome.Ok, 304 to HttpOutcome.NotModified,
                400 to HttpOutcome.Refused, 403 to HttpOutcome.Failed, 413 to HttpOutcome.Refused, 500 to HttpOutcome.Failed,
            ),
            read,
        )
    }

    @Test
    fun withNoRefusalsA400IsAFailure() {
        assertEquals(HttpOutcome.Failed, HttpExchange.outcomeOf(400))
    }

    @Test
    fun aRequestCarriesTheValidatorsItWasGiven() {
        val request = Request.Builder().url("https://kinowo.net/x").validated(etag = "\"v1\"", lastModified = "d").build()
        assertEquals("\"v1\"", request.header("If-None-Match"))
        assertEquals(null, request.header("If-Modified-Since"))
        assertEquals(null, Request.Builder().url("https://kinowo.net/x").validated().build().header("If-None-Match"))
    }
}
