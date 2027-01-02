package pl.kinowo.ui

import android.Manifest
import android.content.Intent
import android.content.Context
import android.content.pm.PackageManager
import android.net.Uri
import androidx.activity.compose.rememberLauncherForActivityResult
import androidx.activity.result.contract.ActivityResultContracts
import androidx.compose.material3.AlertDialog
import androidx.compose.material3.Text
import androidx.compose.material3.TextButton
import androidx.compose.runtime.Composable
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.collectAsState
import androidx.compose.runtime.getValue
import androidx.compose.runtime.mutableStateOf
import androidx.compose.runtime.remember
import androidx.compose.runtime.rememberCoroutineScope
import androidx.compose.runtime.setValue
import androidx.compose.ui.platform.LocalContext
import androidx.compose.ui.res.stringResource
import androidx.core.content.ContextCompat
import androidx.lifecycle.Lifecycle
import androidx.lifecycle.compose.LifecycleEventEffect
import androidx.navigation.compose.NavHost
import androidx.navigation.compose.composable
import androidx.navigation.compose.rememberNavController
import androidx.navigation.toRoute
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.launch
import kotlinx.serialization.Serializable
import pl.kinowo.R
import pl.kinowo.location.LocationCityResolver
import pl.kinowo.model.Catalog
import pl.kinowo.model.City
import pl.kinowo.ui.city.CityChoiceScreen
import pl.kinowo.ui.city.CityConfirmScreen
import pl.kinowo.ui.city.CityGateStart
import pl.kinowo.ui.city.GateStep
import pl.kinowo.SystemClocks
import pl.kinowo.ui.city.LocateButton
import pl.kinowo.ui.city.LocationAccess
import pl.kinowo.ui.city.LocationAsk
import pl.kinowo.ui.common.LocalClock
import pl.kinowo.ui.common.LocalCitySlug
import pl.kinowo.ui.common.LocalCountryCode
import pl.kinowo.ui.common.LocalShareOrigin
import pl.kinowo.ui.detail.DetailScreen
import pl.kinowo.ui.list.ListScreen
import pl.kinowo.ui.update.UpdateRequiredScreen

/** Nav graph: the repertoire list and a per-film detail screen. The detail
 *  screen reads its `Film` straight from the in-memory payload by title, so
 *  there's no per-screen network fetch.
 *
 *  A city gate sits in front of the whole graph: until a city is chosen the
 *  repertoire fetch is suppressed (see [KinowoViewModel.start]) and we resolve
 *  one — by location if granted + in range, else by explicit pick. */
@Composable
fun KinowoApp(viewModel: KinowoViewModel) {
    LaunchedEffect(Unit) { viewModel.start() }
    LifecycleEventEffect(Lifecycle.Event.ON_RESUME) { viewModel.onResume() }

    // The update gate sits in front of the city gate and the repertoire alike.
    val updateStoreUrl = viewModel.updateStoreUrl.collectAsState().value
    val city = viewModel.selectedCity.collectAsState().value
    when (val gate = AppGate.of(updateStoreUrl, city)) {
        is AppGate.UpdateRequired -> UpdateRequired(gate.storeUrl)
        AppGate.ChooseCity -> CityGate(viewModel)
        is AppGate.Repertoire -> CityRepertoire(viewModel, gate.city)
    }
}

/** A version the server no longer serves gets the update screen and nothing else. */
@Composable
private fun UpdateRequired(storeUrl: String) {
    val context = LocalContext.current
    UpdateRequiredScreen(onUpdate = {
        runCatching { context.startActivity(Intent(Intent.ACTION_VIEW, Uri.parse(storeUrl))) }
    })
}

/** The repertoire of the chosen [city], which scopes every film share link. */
@Composable
private fun CityRepertoire(viewModel: KinowoViewModel, city: String) {
    CompositionLocalProvider(
        LocalCitySlug provides city,
        // Share links are country-scoped: a Barcelona film lives on
        // showtimes.cc/es, not on the Polish host.
        LocalShareOrigin provides viewModel.shareOrigin(),
        LocalClock provides viewModel.clock,
        LocalCountryCode provides viewModel.countryCode(),
    ) {
        Repertoire(viewModel)
        NearerCityPrompt(viewModel)
    }
}

/**
 * "You're nearer another city — switch?" prompt. Once a city is chosen, checks
 * (on entry and on every resume) whether a granted-only location fix lands
 * nearer a different supported city; if so, [KinowoViewModel.checkCitySwitch]
 * surfaces a suggestion we render as an [AlertDialog]. The check never requests
 * location permission and fires at most once per `chosen→nearest` pair.
 *
 * A SINGLE [LifecycleEventEffect] covers both "on entry" and "on every resume":
 * `Lifecycle.addObserver` synchronously replays the events needed to bring a
 * freshly-added observer up to the owner's CURRENT state, so an observer added
 * while already RESUMED — true the moment this composes, since a city pick
 * never itself pauses/resumes the activity — fires immediately too. A second,
 * separate `LaunchedEffect(Unit)` used to sit alongside this one to cover
 * "on entry", but that made every mount fire TWO checks back-to-back; the
 * `chooseCityAtGate` "no detected nearest" branch only expects ONE (it's
 * guarded by a one-shot suppressor — the first check consumed it silently, the
 * second found it already spent and could surface a stale "you're nearer X"
 * suggestion). See `NearerCityPromptDoubleCheckTest`.
 *
 * `internal` (not `private`) so a test can mount it directly, the same reason
 * [pl.kinowo.ui.city.CityGate] is.
 */
@Composable
internal fun NearerCityPrompt(viewModel: KinowoViewModel) {
    LifecycleEventEffect(Lifecycle.Event.ON_RESUME) { viewModel.checkCitySwitch() }
    val suggestion = viewModel.citySwitchSuggestion ?: return
    val target = suggestion.target
    AlertDialog(
        onDismissRequest = { viewModel.dismissCitySwitch() },
        title = { Text(stringResource(R.string.nearer_city_title, target.name)) },
        text = { Text(stringResource(R.string.switch_repertoire_question, target.name)) },
        confirmButton = {
            TextButton(onClick = { viewModel.setCity(target.slug) }) { Text(stringResource(R.string.switch_action)) }
        },
        dismissButton = {
            TextButton(onClick = { viewModel.dismissCitySwitch() }) { Text(stringResource(R.string.not_now)) }
        },
    )
}

/**
 * First-launch city resolution. Requests coarse location; on grant + a fix
 * within 100 km of a supported city, ASKS the user to confirm that city
 * ([CityConfirmScreen]) rather than adopting it silently. On denial, no fix,
 * out-of-range, or "choose other", falls back to [CityChoiceScreen].
 */
@Composable
private fun CityGate(viewModel: KinowoViewModel) {
    val context = LocalContext.current
    val resolver = remember { LocationCityResolver(context, SystemClocks::elapsedRealtimeNanos) }
    CityGate(
        // `gateStart`, not `selectedCountryCode`: the gate must be able to tell
        // "still reading the stored choices" from "nothing stored", and only the
        // former is a reason to wait. See its doc on the ViewModel.
        start = viewModel.gateStart.collectAsState().value,
        catalog = viewModel.countryCatalog.collectAsState().value,
        actions = GateActions(
            onPick = { city, nearest -> viewModel.chooseCityAtGate(city.slug, nearest?.slug) },
            onConfirm = { viewModel.adoptDetectedCity(it) },
            onCountry = { viewModel.setCountry(it) },
        ),
        locate = NearestCity(inCountry = resolver::resolveNearestCity, anyCountry = resolver::resolveNearestCityAnyCountry),
    )
}

/** What the gate's screens ask of the app: a picked city (with the detected nearest, if any), a confirmed one, a country. */
internal class GateActions(
    val onPick: (City, City?) -> Unit,
    val onConfirm: (City) -> Unit,
    val onCountry: (String) -> Unit,
)

/** The nearest supported city to the device: within one country's cities, or across every country's. */
internal class NearestCity(
    val inCountry: suspend (String, List<City>) -> City?,
    val anyCountry: suspend (List<City>) -> City?,
)

/**
 * The gate's own state machine, with the ViewModel and CoreLocation lifted out
 * so a test can drive it: [start] says which country to scope to and whether a
 * located city may be offered at all (null while the stored choices are still
 * being read); [locate] maps a country + the catalog's cities to the
 * nearest one within 100 km (the first-launch attempt, scoped to the country
 * the user is already in), or does the same search
 * across every country (the chooser's manual "use my location" button, which
 * must find the right city even when the country tab currently open isn't the
 * one the device is actually in).
 */
@Composable
internal fun CityGate(
    start: CityGateStart?,
    catalog: Catalog,
    actions: GateActions,
    locate: NearestCity,
) {
    val context = LocalContext.current
    val scope = rememberCoroutineScope()
    val gate = remember { GateState() }

    val search = GateSearch(gate, catalog.cities, locate, scope)

    val permissionLauncher = rememberLauncherForActivityResult(
        ActivityResultContracts.RequestPermission(),
    ) { granted ->
        // `locating` is only ever true for the chooser's own button (see GateState).
        val access = if (granted) LocationAccess.Granted else LocationAccess.Missing
        val ask = if (gate.locating) LocationAsk.ChooserButton else LocationAsk.FirstLaunch
        // The dialog has just answered, so a step never asks it again.
        search.carryOut(GateStep.afterPermission(access, ask, start?.countryCode), askPermission = gate::denied)
    }
    val askPermission = { permissionLauncher.launch(Manifest.permission.ACCESS_COARSE_LOCATION) }

    // Keyed on the start rather than fired once: it arrives asynchronously and
    // changes when the user switches countries, and each value gets its own
    // resolution scoped to it. Waiting out the null is what keeps a freshly
    // chosen Germany from being searched as Poland; clearing the previous
    // answers is what stops the outgoing country's city from being offered
    // while the new one resolves.
    LaunchedEffect(start) {
        val opening = start ?: return@LaunchedEffect
        gate.restart()
        // The user reached this gate by naming a country, so the answer they are
        // owed is that country's cities — not a location fix, and not the
        // permission dialog that taking one would raise.
        search.carryOut(GateStep.opening(opening, coarseLocationAccess(context)), askPermission)
    }

    // The chooser's own "use my location" button — re-runs the same check on
    // demand instead of only once on first launch, but unscoped: reuses
    // `permissionLauncher` rather than a parallel permission flow.
    fun locateMe() {
        gate.locating = true
        gate.locateFailed = false
        search.carryOut(GateStep.locateMe(coarseLocationAccess(context)), askPermission)
    }

    GateContent(gate, catalog, start?.countryCode, actions, onLocateMe = ::locateMe)
}

/** Carries out a [GateStep]. A resolution attempt is the first-launch one scoped to the gate's country, or the
 *  chooser's own "use my location" button's, which searches every country so it finds the right city even when the
 *  country tab open at the moment isn't the one the device is actually in — `onConfirm` (wired at the ViewModel)
 *  switches the app's country to match. */
private class GateSearch(
    private val gate: GateState,
    private val cities: List<City>,
    private val locate: NearestCity,
    private val scope: CoroutineScope,
) {
    fun carryOut(step: GateStep, askPermission: () -> Unit) {
        when (step) {
            GateStep.ResolveAnywhere -> resolve(LocationAsk.ChooserButton) { locate.anyCountry(cities) }
            is GateStep.ResolveIn -> resolve(LocationAsk.FirstLaunch) { locate.inCountry(step.countryCode, cities) }
            GateStep.ShowChooser -> gate.showChooser = true
            GateStep.AskPermission -> askPermission()
            GateStep.Denied -> gate.denied()
        }
    }

    private fun resolve(ask: LocationAsk, find: suspend () -> City?) {
        scope.launch {
            val city = find()
            if (city != null) gate.found(city) else gate.missed(ask)
        }
    }
}

@Composable
private fun GateContent(
    gate: GateState,
    catalog: Catalog,
    countryCode: String?,
    actions: GateActions,
    onLocateMe: () -> Unit,
) {
    val city = gate.detected
    when {
        gate.showChooser -> CityChoiceScreen(
            catalog = catalog,
            onPick = { actions.onPick(it, gate.nearest) },
            selectedCountryCode = countryCode,
            onCountry = actions.onCountry,
            locate = LocateButton(onClick = onLocateMe, busy = gate.locating, failed = gate.locateFailed),
        )
        city != null -> CityConfirmScreen(
            city = city,
            onConfirm = { actions.onConfirm(city) },
            onChooseOther = { gate.detected = null; gate.showChooser = true },
        )
        // else: still resolving (or still waiting for the stored country) — keep
        // the screen blank (no flash) until the fix lands or the chooser/confirm
        // takes over.
    }
}

private fun coarseLocationAccess(context: Context): LocationAccess {
    val permission = ContextCompat.checkSelfPermission(context, Manifest.permission.ACCESS_COARSE_LOCATION)
    return if (permission == PackageManager.PERMISSION_GRANTED) LocationAccess.Granted else LocationAccess.Missing
}

/** What the gate is showing: the location attempt's outcome and the chooser's own flags. */
private class GateState {
    /** Show the chooser once the location attempt is done without a hit — until then it
     *  stays hidden so the chooser doesn't flash before the fix lands. */
    var showChooser by mutableStateOf(false)
    /** The detected city awaiting the user's confirmation (null until a fix lands on a
     *  supported city). */
    var detected by mutableStateOf<City?>(null)
    /** The detected nearest city, retained even after "choose other" clears [detected], so a
     *  deliberate pick of a different city can pre-suppress the "you're nearer …" prompt
     *  that would otherwise fire on the next screen. */
    var nearest by mutableStateOf<City?>(null)
    /** An attempt is in flight AND was triggered by the chooser's own "use my location"
     *  button — the first-launch attempt never sets this, so a denial/miss there stays
     *  silent. Doubles as the button's busy flag. */
    var locating by mutableStateOf(false)
    /** The last MANUAL attempt found nothing within 100 km, or was denied. Shown inline on
     *  the chooser; cleared on the next attempt or a fresh gate open. */
    var locateFailed by mutableStateOf(false)

    fun restart() {
        detected = null
        nearest = null
        showChooser = false
        locating = false
        locateFailed = false
    }

    /** A hit. [showChooser] may already be true — a manual tap runs from the chooser itself
     *  — so it must explicitly hand control back to the confirm screen. */
    fun found(city: City) {
        detected = city
        nearest = city
        showChooser = false
        locating = false
    }

    /** A miss only reports [locateFailed] for the manual button; a first-launch miss stays
     *  silent and just opens the chooser. */
    fun missed(ask: LocationAsk) {
        showChooser = true
        if (ask == LocationAsk.ChooserButton) locateFailed = true
        locating = false
    }

    fun denied() {
        showChooser = true
        if (locating) locateFailed = true
        locating = false
    }
}

/** The repertoire list: the nav graph's start. */
@Serializable
internal data object FilmList

/** One film's detail screen. Typed routes encode [title] themselves, so a `/`,
 *  `?`, `%` or diacritic arrives exactly (FilmDetailNavigationTest). */
@Serializable
internal data class FilmDetail(val title: String)

// `internal` (not `private`) so the on-device deep-link test can mount the real
// nav graph directly, without going through the CityGate's location flow.
@Composable
internal fun Repertoire(viewModel: KinowoViewModel) {
    val nav = rememberNavController()
    // A deep link asked to open a specific film: navigate once the title has
    // been confirmed present in the loaded repertoire (set by the ViewModel).
    val pendingFilm = viewModel.pendingFilmNav
    LaunchedEffect(pendingFilm) {
        val title = pendingFilm ?: return@LaunchedEffect
        nav.navigate(FilmDetail(title))
        viewModel.clearPendingFilmNav()
    }
    NavHost(navController = nav, startDestination = FilmList) {
        composable<FilmList> {
            ListScreen(viewModel = viewModel, onOpenFilm = { title -> nav.navigate(FilmDetail(title)) })
        }
        composable<FilmDetail> { entry ->
            val title = entry.toRoute<FilmDetail>().title
            // Observe both maps so the screen fills in synopsis/trailers when
            // the parallel /api/details fetch lands after navigation.
            val films by viewModel.films.collectAsState()
            val details by viewModel.details.collectAsState()
            DetailScreen(
                film = films.firstOrNull { it.title == title },
                details = details[title],
                onBack = { nav.popBackStack() },
            )
        }
    }
}
