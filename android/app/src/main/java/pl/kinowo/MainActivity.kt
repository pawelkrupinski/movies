package pl.kinowo

import android.content.Context
import android.content.Intent
import android.graphics.Color
import android.os.Build
import android.os.Bundle
import androidx.activity.ComponentActivity
import androidx.activity.SystemBarStyle
import androidx.activity.compose.setContent
import androidx.activity.enableEdgeToEdge
import androidx.activity.viewModels
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.material3.Surface
import androidx.compose.ui.Modifier
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.semantics.testTagsAsResourceId
import androidx.lifecycle.ViewModelProvider
import androidx.lifecycle.lifecycleScope
import kotlinx.coroutines.flow.distinctUntilChanged
import kotlinx.coroutines.flow.drop
import kotlinx.coroutines.flow.launchIn
import kotlinx.coroutines.flow.onEach
import androidx.compose.runtime.CompositionLocalProvider
import java.time.Clock
import pl.kinowo.ui.common.LocalClock
import okhttp3.OkHttpClient
import pl.kinowo.auth.AuthRepository
import pl.kinowo.auth.SharedPrefsPendingVerifierStore
import pl.kinowo.auth.HttpHiddenFilmsClient
import pl.kinowo.auth.HttpLanguageClient
import pl.kinowo.data.CatalogCache
import pl.kinowo.data.CatalogRepository
import pl.kinowo.data.ClientSupportGate
import pl.kinowo.data.DetailsRepository
import pl.kinowo.data.JsonListCache
import pl.kinowo.data.RepertoireRepository
import pl.kinowo.data.UserPreferences
import pl.kinowo.location.LocationCityResolver
import pl.kinowo.model.Country
import pl.kinowo.model.Film
import pl.kinowo.model.FilmDetails
import pl.kinowo.model.LanguageDefault
import pl.kinowo.net.KinowoApi
import pl.kinowo.net.appUserAgent
import pl.kinowo.net.PersistentCookieJar
import pl.kinowo.ui.KinowoApp
import pl.kinowo.ui.KinowoViewModel
import pl.kinowo.ui.LocaleWrapper
import pl.kinowo.ui.dev.ShowtimeTuningScreen
import pl.kinowo.ui.theme.Background
import pl.kinowo.ui.theme.KinowoTheme

/**
 * Single-activity entry point. Manual dependency wiring (this app's
 * composition root — no DI framework needed at this size): the process's
 * shared OkHttp client from [KinowoApplication], the [KinowoApi], a file cache, the repository,
 * DataStore prefs, and the auth + state-sync collaborators — all handed to
 * the [KinowoViewModel].
 */
class MainActivity : ComponentActivity() {

    // The country selected at the moment this activity was created — used to
    // pick the API base URL (applied before the first frame). A later switch
    // persists a new code and calls recreate(), so the whole graph re-wires
    // against the new deployment. The forced UI language is a separate,
    // independent pick — see attachBaseContext and UserPreferences.selectedLanguageTag.
    private val country: Country by lazy { Country.byCode(UserPreferences(applicationContext).blockingCountryCode()) }

    private val viewModel: KinowoViewModel by viewModels {
        (application as KinowoGraphProvider).viewModelFactory(country)
    }

    // Force the user's selected UI language regardless of the device locale and
    // regardless of the selected country — the two are independent picks now (see
    // UserPreferences.selectedLanguageTag). Until the user explicitly picks a
    // language, LanguageDefault resolves one from the device's own locale/region,
    // so a fresh install still reads in a sensible language before any pick exists.
    override fun attachBaseContext(newBase: Context) {
        val tag = UserPreferences(newBase).blockingLanguageTag() ?: LanguageDefault.resolve(newBase)
        super.attachBaseContext(LocaleWrapper.wrap(newBase, tag))
    }

    override fun onCreate(savedInstanceState: Bundle?) {
        // The app is dark-only (see KinowoTheme). Force the dark system-bar
        // style so the status/nav-bar icons stay light regardless of the
        // device's night mode — the default `auto` style derives icon colour
        // from the system setting, which on a light-mode device yields dark
        // icons that vanish against our near-black background (the status bar
        // then reads as an empty gap at the top).
        enableEdgeToEdge(
            statusBarStyle = SystemBarStyle.dark(Color.TRANSPARENT),
            navigationBarStyle = SystemBarStyle.dark(Color.TRANSPARENT),
        )
        super.onCreate(savedInstanceState)
        watchCountry()
        watchLanguage()
        // A restored activity is not a new link: `recreate()` (rotation, a
        // language switch) and a restore after process death both relaunch
        // with an intent whose link was already handled — replayed, it would
        // re-apply its filters over the user's later changes and reopen its
        // film. A cross-country link that must survive its own country-switch
        // recreate is carried by the ViewModel instead (see
        // [KinowoViewModel.handleDeepLink]).
        if (savedInstanceState == null) consumeLinks(intent)
        showContent()
    }

    private fun watchCountry() {
        // Re-create the activity when the selected country changes so the API base
        // URL is re-derived at wiring time. `recreate()` alone is NOT enough to
        // re-point the data layer: like any configuration change it RETAINS the
        // ViewModel (via `by viewModels()`), so the KinowoApi built in the factory
        // keeps the previous country's baseUrl — repertoire requests would keep
        // hitting the old deployment (a UK city fetched from the PL backend returns
        // an empty 200, rendering as "no showings"). Clear the ViewModelStore first
        // so the factory re-runs and re-wires KinowoApi at the new baseUrl.
        // `drop(1)` skips the current value (the initial emission).
        UserPreferences(applicationContext).selectedCountryCode
            .drop(1)
            .onEach { code ->
                if (Country.byCode(code).code != country.code) {
                    viewModelStore.clear()
                    recreate()
                }
            }
            .launchIn(lifecycleScope)
    }

    private fun watchLanguage() {
        // Re-create the activity when the selected LANGUAGE changes so
        // attachBaseContext re-runs and forces the new locale. Deliberately
        // recreate() ONLY — unlike the country watcher above, this must NOT clear
        // the ViewModelStore: a pure language change never touches KinowoApi's
        // base URL (that's still keyed on country), so nothing in the retained
        // ViewModel is stale. Clearing it here would just force a wasteful full
        // data reload for a change that only needed new strings. This asymmetry
        // between the two watchers is intentional — don't "fix" it into symmetry.
        // `distinctUntilChanged` first: the flow re-emits the same tag on EVERY
        // prefs write (it maps the whole store), and each would recreate.
        UserPreferences(applicationContext).selectedLanguageTag
            .distinctUntilChanged()
            .drop(1)
            .onEach { recreate() }
            .launchIn(lifecycleScope)
    }

    private fun showContent() {
        // Non-prod tweak screen, gated behind a launch extra so it never shows in
        // a normal run, AND behind TUNING_ENABLED so it's compiled out
        // of the public `release` build (it's on for `debug` + `tuneRelease`).
        // The "Kinowo Tune" launcher icon (TuningLauncherActivity, src/tuning)
        // passes the extra; or via adb:
        //   adb shell am start -n pl.kinowo/.MainActivity --ez kinowo_tuning true
        val tuning = TUNING_ENABLED && intent.getBooleanExtra("kinowo_tuning", false)
        setContent {
            KinowoTheme {
                // testTagsAsResourceId: the :baselineprofile journey (UiAutomator)
                // finds the poster grid and detail screen by their testTags.
                Surface(modifier = Modifier.fillMaxSize().semantics { testTagsAsResourceId = true }, color = Background) {
                    if (tuning) CompositionLocalProvider(LocalClock provides viewModel.clock) { ShowtimeTuningScreen() } else KinowoApp(viewModel)
                }
            }
        }
    }

    // The OAuth callback bounces back as `kinowo://auth-done?code=…`. With
    // `singleTask` launch mode a redirect into the already-running app lands
    // here; a cold start (app was killed) lands in onCreate's intent instead,
    // so both paths funnel through this.
    override fun onNewIntent(intent: Intent) {
        super.onNewIntent(intent)
        setIntent(intent)
        consumeLinks(intent)
    }

    private fun consumeLinks(intent: Intent) {
        handleAuthDeepLink(intent)
        handleNavDeepLink(intent)
    }

    private fun handleAuthDeepLink(intent: Intent?) {
        val data = intent?.data ?: return
        if (data.scheme == "kinowo" && data.host == "auth-done") {
            data.getQueryParameter("code")?.let { viewModel.handleAuthRedirect(it) }
        }
    }

    // A kinowo.net App Link or kinowo://<city>/… link. The ViewModel parses
    // it (rejecting the auth-done callback handled above), switches the city, and
    // applies the filters + film. Harmless on a plain MAIN/LAUNCHER start: a null
    // or unrecognised data URI is a no-op.
    private fun handleNavDeepLink(intent: Intent?) {
        intent?.data?.let { viewModel.handleDeepLink(it.toString()) }
    }
}

/**
 * The Application supplies the ViewModel graph: the real app's is
 * [KinowoApplication]; an activity-level test swaps in an offline one.
 */
interface KinowoGraphProvider {
    fun viewModelFactory(country: Country): ViewModelProvider.Factory
}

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
): KinowoViewModel.Factory {
    // The installed versionName (there is no BuildConfig — see NoBuildConfigTest);
    // an unreadable one is "" which never parses, so it is treated as supported.
    val appVersion = runCatching {
        context.packageManager.getPackageInfo(context.packageName, 0).versionName
    }.getOrNull().orEmpty()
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
    return KinowoViewModel.Factory(
        repository, detailsRepository, UserPreferences(context), authRepository,
        hiddenFilmsClient, languageClient, api, catalogRepository, LocationCityResolver(context, elapsedRealtimeNanos),
        ClientSupportGate(api, appVersion), clock,
    )
}
