package pl.kinowo.net

import okhttp3.CookieJar
import okhttp3.OkHttpClient
import java.util.concurrent.TimeUnit

private const val CONNECT_TIMEOUT_SECONDS = 15L
private const val READ_TIMEOUT_SECONDS = 20L

/** The process's one OkHttp client's configuration (a leaf: it makes the client every request goes through):
 *  the session [cookieJar] and the timeouts. [pl.kinowo.KinowoApplication] builds it once and shares it. */
fun sharedHttpClientBuilder(cookieJar: CookieJar): OkHttpClient.Builder = OkHttpClient.Builder()
    .cookieJar(cookieJar)
    .connectTimeout(CONNECT_TIMEOUT_SECONDS, TimeUnit.SECONDS)
    .readTimeout(READ_TIMEOUT_SECONDS, TimeUnit.SECONDS)
