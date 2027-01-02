package pl.kinowo.deeplink

import java.net.URI
import java.net.URISyntaxException
import java.net.URLDecoder

/** The OAuth callback `kinowo://auth-done?code=…` the server bounces back to: [DeepLink] never reads it as a city. */
object AuthCallback {
    /** The one-shot code of a callback [link], or null for any other link, a callback with no code, or no link. */
    fun codeOf(link: String?): String? {
        if (link == null) return null
        val uri = try {
            URI(link)
        } catch (_: URISyntaxException) {
            return null
        }
        if (uri.scheme != "kinowo" || uri.host != "auth-done") return null
        return uri.rawQuery.orEmpty().split("&")
            .map { it.substringBefore("=") to it.substringAfter("=", "") }
            .firstOrNull { (name, _) -> name == "code" }
            ?.let { (_, value) -> URLDecoder.decode(value, "UTF-8") }
    }
}
