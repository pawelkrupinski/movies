package pl.kinowo

import android.content.Context
import android.os.Build
import android.util.Log
import androidx.lifecycle.ViewModel
import androidx.lifecycle.ViewModelProvider
import java.time.Clock
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.SupervisorJob
import okhttp3.OkHttpClient
import pl.kinowo.auth.AuthRepository
import pl.kinowo.auth.HiddenFilmsClient
import pl.kinowo.auth.HttpHiddenFilmsClient
import pl.kinowo.auth.HttpLanguageClient
import pl.kinowo.auth.LanguageClient
import pl.kinowo.auth.SharedPrefsPendingVerifierStore
import pl.kinowo.auth.StateSyncService
import pl.kinowo.data.CatalogCache
import pl.kinowo.data.CatalogRepository
import pl.kinowo.data.ClientSupportGate
import pl.kinowo.data.DetailsRepository
import pl.kinowo.data.JsonListCache
import pl.kinowo.data.RepertoireRepository
import pl.kinowo.data.UserPreferences
import pl.kinowo.location.GrantedLocationSource
import pl.kinowo.location.LocationCityResolver
import pl.kinowo.model.Country
import pl.kinowo.model.Film
import pl.kinowo.model.FilmDetails
import pl.kinowo.net.CinemaCatalogApi
import pl.kinowo.net.KinowoApi
import pl.kinowo.net.PersistentCookieJar
import pl.kinowo.net.appUserAgent
import pl.kinowo.ui.KinowoViewModel

/**
 * The composition root's object graph for [country]'s deployment, over the
 * process's one [httpClient] (see [KinowoApplication]) so the session cookie set
 * at `/auth/exchange` is carried on `/api/me`, `/api/me/{country}/hidden-films`,
 * etc. — which only works if every one of them, auth included, talks to the
 * SAME host.
 */
internal fun kinowoViewModelFactory(
    context: Context,
    country: Country,
    httpClient: OkHttpClient,
    cookieJar: PersistentCookieJar,
    /** The wiring of time, built by the application root: the wall clock and the monotonic one. */
    clock: Clock,
    elapsedRealtimeNanos: () -> Long,
): KinowoViewModelFactory {
    // The installed versionName (there is no BuildConfig — see NoBuildConfigTest);
    // an unreadable one is "" which never parses, so it is treated as supported.
    val appVersion = runCatching {
        context.packageManager.getPackageInfo(context.packageName, 0).versionName
    }.onFailure { Log.e("KinowoGraph", "unreadable installed version", it) }.getOrNull().orEmpty()
    val userAgent = appUserAgent(appVersion, Build.VERSION.RELEASE, Build.VERSION.SDK_INT)
    val api = KinowoApi(baseUrl = country.baseUrl, client = httpClient, userAgent = userAgent)
    val repository = RepertoireRepository(api, JsonListCache.inAppCache(context, "repertoire", Film.serializer()))
    val detailsRepository = DetailsRepository(api, JsonListCache.inAppCache(context, "details", FilmDetails.serializer()))
    val authRepository = AuthRepository(httpClient, cookieJar, baseUrl = country.baseUrl,
        pendingVerifier = SharedPrefsPendingVerifierStore(context), userAgent = userAgent)
    val hiddenFilmsClient = HttpHiddenFilmsClient(baseUrl = country.baseUrl, client = httpClient, userAgent = userAgent)
    val languageClient = HttpLanguageClient(baseUrl = country.baseUrl, client = httpClient, userAgent = userAgent)
    // The country/city catalog: seeded from the bundled assets snapshot (so a
    // fresh install renders offline and the first fetch already carries the
    // build's ETag), refreshed via `api` (KinowoApi implements CatalogApi),
    // persisted in filesDir — durable, unlike cacheDir, which the OS may evict
    // under storage pressure. Country-agnostic, so any deployment's base works.
    val catalogRepository = CatalogRepository(api, CatalogCache.inAppFiles(context), CatalogCache.bundledSeed(context))
    return KinowoViewModelFactory(
        repository, detailsRepository, UserPreferences(context), authRepository,
        hiddenFilmsClient, languageClient, api, catalogRepository, LocationCityResolver(context, elapsedRealtimeNanos),
        ClientSupportGate(api, appVersion), clock,
    )
}

/** Builds the [KinowoViewModel] with the one scope it shares with its [StateSyncService]. */
class KinowoViewModelFactory(
    private val repository: RepertoireRepository,
    private val detailsRepository: DetailsRepository,
    private val prefs: UserPreferences,
    internal val authRepository: AuthRepository,
    internal val hiddenFilmsClient: HiddenFilmsClient,
    internal val languageClient: LanguageClient,
    private val catalogApi: CinemaCatalogApi,
    private val catalogRepository: CatalogRepository,
    private val location: GrantedLocationSource,
    private val clientSupportGate: ClientSupportGate,
    private val clock: Clock,
) : ViewModelProvider.Factory {
    override fun <T : ViewModel> create(modelClass: Class<T>): T {
        // What the default `viewModelScope` would be; built here so the sync
        // service shares it and is cancelled with the ViewModel.
        val scope = CoroutineScope(SupervisorJob() + Dispatchers.Main.immediate)
        val sync = StateSyncService(prefs, authRepository.user, hiddenFilmsClient, languageClient, scope)
        val viewModel = KinowoViewModel(
            repository, detailsRepository, prefs, authRepository, sync,
            catalogApi, catalogRepository, location, clientSupportGate, clock, scope,
        )
        // The checked cast: a factory asked for any other class fails here.
        return checkNotNull(modelClass.cast(viewModel))
    }
}
