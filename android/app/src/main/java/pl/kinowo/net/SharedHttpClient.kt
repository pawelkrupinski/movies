package pl.kinowo.net

import okhttp3.CookieJar
import okhttp3.OkHttpClient
import okhttp3.Request
import okhttp3.ResponseBody
import java.io.IOException
import java.util.concurrent.TimeUnit

private const val CONNECT_TIMEOUT_SECONDS = 15L
private const val READ_TIMEOUT_SECONDS = 20L

/** The process's one OkHttp client's configuration (a leaf: it makes the client every request goes through):
 *  the session [cookieJar] and the timeouts. [pl.kinowo.KinowoApplication] builds it once and shares it. */
fun sharedHttpClientBuilder(cookieJar: CookieJar): OkHttpClient.Builder = OkHttpClient.Builder()
    .cookieJar(cookieJar)
    .connectTimeout(CONNECT_TIMEOUT_SECONDS, TimeUnit.SECONDS)
    .readTimeout(READ_TIMEOUT_SECONDS, TimeUnit.SECONDS)

/** Send [request] and [read] the body of a 2xx answer; any other status is an IOException. Blocks its thread. */
fun <T> OkHttpClient.successful(request: Request, read: (ResponseBody) -> T): T =
    newCall(request).execute().use { response ->
        if (!response.isSuccessful) throw IOException("HTTP ${response.code}")
        read(response.body)
    }
