package pl.kinowo.ui.list

import androidx.compose.ui.semantics.selected
import androidx.compose.runtime.CompositionLocalProvider
import pl.kinowo.ui.common.LocalOutsideDays
import androidx.activity.compose.BackHandler
import androidx.compose.foundation.background
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.BoxScope
import androidx.compose.foundation.layout.Column
import androidx.compose.foundation.layout.WindowInsets
import androidx.compose.foundation.layout.fillMaxSize
import androidx.compose.foundation.layout.imePadding
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.systemBars
import androidx.compose.foundation.layout.width
import androidx.compose.foundation.layout.windowInsetsPadding
import androidx.compose.foundation.lazy.grid.rememberLazyGridState
import androidx.compose.material3.ExperimentalMaterial3Api
import androidx.compose.material3.SheetState
import androidx.compose.material3.Surface
import androidx.compose.material3.pulltorefresh.PullToRefreshBox
import androidx.compose.material3.rememberModalBottomSheetState
import androidx.compose.runtime.Composable
import androidx.compose.runtime.LaunchedEffect
import androidx.compose.runtime.collectAsState
import androidx.compose.runtime.getValue
import androidx.compose.runtime.remember
import androidx.compose.runtime.rememberCoroutineScope
import androidx.compose.runtime.setValue
import androidx.compose.runtime.mutableStateOf
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.platform.LocalContext
import androidx.compose.ui.res.stringResource
import androidx.compose.ui.unit.dp
import kotlinx.coroutines.delay
import kotlinx.coroutines.launch
import pl.kinowo.model.today
import pl.kinowo.R
import pl.kinowo.filter.FilterFacets
import pl.kinowo.filter.DateFilter
import androidx.compose.ui.unit.Dp
import androidx.compose.foundation.lazy.grid.LazyGridState
import pl.kinowo.model.Film
import pl.kinowo.ui.KinowoViewModel
import pl.kinowo.ui.TopBarLayout
import pl.kinowo.ui.common.labelText
import pl.kinowo.ui.common.viewportWidthDp
import dev.chrisbanes.haze.HazeState
import dev.chrisbanes.haze.blur.hazeBlur
import dev.chrisbanes.haze.hazeSource

/** How long the newly selected day's label and the swipe hint stay up. */
private const val DAY_LABEL_MS = 700L
private const val SWIPE_HINT_MS = 2_500L

@OptIn(ExperimentalMaterial3Api::class)
@Composable
fun ListScreen(viewModel: KinowoViewModel, onOpenFilm: (String) -> Unit) {
    val films by viewModel.films.collectAsState()
    val isLoading by viewModel.isLoading.collectAsState()
    val error by viewModel.error.collectAsState()
    // Observed here (not read off the StateFlow inside the VM) so hiding a film
    // or unticking a cinema recomposes the grid — see filmsFor's comment.
    val hidden by viewModel.hiddenFilms.collectAsState()
    // The one cinema axis: an exclusion set the Filtry sheet's "Kina" section writes.
    val disabledCinemas by viewModel.disabledCinemas.collectAsState()

    // Wide viewports (tablets, and phones rotated to landscape) host search
    // inline on the top bar; narrow ones (portrait phones) keep it as the
    // floating bottom pill. Keyed off the LIVE viewport width (viewportWidthDp),
    // so a phone moves search into the bar — and spreads the date pills evenly —
    // the moment it's rotated to landscape, matching iOS. The width-driven chip
    // and rating metrics deliberately stay locked to the portrait width. See
    // TopBarLayout and LayoutWidth.
    val wide = TopBarLayout.searchInline(viewportWidthDp())

    var showFilters by remember { mutableStateOf(false) }
    val sheetState = rememberModalBottomSheetState(skipPartiallyExpanded = true)

    val moviesLoaded = films.isNotEmpty()
    val swipe = rememberDaySwipe(viewModel, moviesLoaded)
    PosterPurgeEffect(viewModel, moviesLoaded)

    Box(Modifier.fillMaxSize()) {
        // Edge-to-edge: keep the custom top chrome below the status bar and the
        // grid above the nav bar. (DetailScreen's Scaffold handles its own insets.)
        Column(Modifier.fillMaxSize().windowInsetsPadding(WindowInsets.systemBars)) {
            TopChrome(viewModel, films, wide, swipe) { showFilters = true }

            val fetch = if (isLoading) Fetch.Running else Fetch.Settled
            ListBody(
                viewModel = viewModel,
                content = ListContent.of(fetch, error, filmCount = films.size),
                listing = Listing(films, hidden, disabledCinemas),
                carousel = swipe.carousel,
                wide = wide,
                onOpenFilm = onOpenFilm,
            )
        }

        CentreOverlay(swipe.hint, swipe.tabLabel)
    }

    FiltersSheetHost(viewModel, films, showFilters, sheetState) { showFilters = false }
}

/** What swiping between days shows: the carousel's wiring, the highlighted pill and the two centre overlays. */
private class DaySwipe(
    val carousel: Carousel,
    val highlighted: DateFilter,
    val hint: SwipeHint,
    val tabLabel: String?,
)

private enum class SwipeHint { Shown, Hidden }

/**
 * The grid has no day tabs — the selected day is changed by swiping the grid
 * horizontally (left = next day, right = previous, wrapping the ordered day
 * list). Two affordances stand in for an explicit control (mirroring the iOS app):
 *  • a momentary centre label naming the day on each swipe, and
 *  • a once-a-day swipe hint until the user's first-ever swipe.
 */
@Composable
private fun rememberDaySwipe(viewModel: KinowoViewModel, moviesLoaded: Boolean): DaySwipe {
    val tabLabel = rememberDayLabelFlash(viewModel.dateFilter, viewModel.dateFilter.labelText())
    var showSwipeHint by remember { mutableStateOf(false) }

    // The centre column's vertical scroll, hoisted so the revealed neighbours can
    // mirror it during a drag — the new day slides in showing the same rows, and
    // the committed day keeps that position (lands where the user was, not the
    // top), so swiping between days continues browsing the same region.
    val sharedScroll = rememberLazyGridState()

    // Commit a swiped-to day as the new selection. Wraparound is already applied
    // by the carousel (it hands back the actual neighbour preset). The first
    // committed swipe also retires the once-a-day hint.
    val onCommitDay: (DateFilter) -> Unit = { day ->
        selectDayKeepingTopFlat(sharedScroll) { viewModel.dateFilter = day }
        showSwipeHint = false
        viewModel.markSwiped()
    }

    // Which day pill is highlighted. At rest it tracks viewModel.dateFilter; during a
    // drag the carousel flips it (via onPreviewDay) to the day a release would
    // commit to, the moment the drag crosses the commit threshold — a highlight-
    // only PREVIEW that leaves the selection, grid, and scroll untouched. Kept
    // in sync with viewModel.dateFilter so a pill TAP (which sets viewModel.dateFilter) and a
    // committed swipe both land the highlight on the new day with no flicker.
    var previewDay by remember { mutableStateOf(viewModel.dateFilter) }
    LaunchedEffect(viewModel.dateFilter) { previewDay = viewModel.dateFilter }

    SwipeHintEffect(viewModel, moviesLoaded) { showSwipeHint = it }
    val hint = if (showSwipeHint) SwipeHint.Shown else SwipeHint.Hidden
    return DaySwipe(Carousel(sharedScroll, onCommitDay, onPreviewDay = { previewDay = it }), previewDay, hint, tabLabel)
}

/** Above the grid: the date bar, and on a split city's first visit the area dialog. Nothing sits between the date
 *  bar and the grid: the cinema filter lives in the Filtry sheet ("Kina"), not in a pulldown bar here. */
@Composable
private fun TopChrome(viewModel: KinowoViewModel, films: List<Film>, wide: Boolean, swipe: DaySwipe, onOpenFilters: () -> Unit) {
    // `catalog` carries the city's area grouping, which the Filtry sheet renders as
    // groups on a split city (e.g. London) and the first-visit area dialog reads.
    val catalog by viewModel.catalog.collectAsState()
    val selectedCity by viewModel.selectedCity.collectAsState()
    val areaPickerSeen by viewModel.areaPickerSeenCities.collectAsState()
    // Scopes the Filtry icon's "any filter on?" check to this city — the
    // excluded set is global across cities.
    val cityCinemas = remember(films) { FilterFacets.allCinemas(films) }

    DateBar(
        wide = wide,
        highlighted = swipe.highlighted,
        filtersActive = viewModel.filtersActive(cityCinemas),
        search = SearchText(viewModel.search, onChange = { viewModel.search = it }),
        onSelect = { day -> selectDayKeepingTopFlat(swipe.carousel.sharedScroll) { viewModel.dateFilter = day } },
        onOpenFilters = onOpenFilters,
    )

    // First visit to a split city: ask which areas to show (all
    // pre-selected). Shown once per city; no-op on flat cities.
    catalog.cityAwaitingAreaPick(selectedCity, areaPickerSeen)?.let { city ->
        AreaPickerDialog(
            catalog = catalog,
            onConfirm = { kept -> viewModel.completeAreaPicker(city, kept) },
        )
    }
}

/** Flash the newly-selected day's label on each swipe, then fade it after 0.7 s. Re-keying on [dateFilter] cancels
 *  the previous delay, so back-to-back swipes don't leave a stale label stuck. Skips the very first composition (no
 *  swipe happened — just don't flash on arrival). Returns the label to show, or null. */
@Composable
private fun rememberDayLabelFlash(dateFilter: DateFilter, label: String): String? {
    var tabLabel by remember { mutableStateOf<String?>(null) }
    var seenFirstDay by remember { mutableStateOf(false) }
    LaunchedEffect(dateFilter) {
        if (!seenFirstDay) {
            seenFirstDay = true
            return@LaunchedEffect
        }
        tabLabel = label
        delay(DAY_LABEL_MS)
        tabLabel = null
    }
    return tabLabel
}

/** Surface the swipe hint the moment the first repertoire load lands, gated to once per calendar day until the first
 *  swipe. The decision reads DataStore directly (see KinowoViewModel.shouldShowSwipeHint). */
@Composable
private fun SwipeHintEffect(viewModel: KinowoViewModel, moviesLoaded: Boolean, onVisible: (Boolean) -> Unit) {
    val clock = viewModel.clock
    LaunchedEffect(moviesLoaded) {
        if (moviesLoaded) flashSwipeHint(viewModel, clock.today().toString(), onVisible)
    }
}

private suspend fun flashSwipeHint(viewModel: KinowoViewModel, today: String, onVisible: (Boolean) -> Unit) {
    if (viewModel.shouldShowSwipeHint(today)) {
        onVisible(true)
        viewModel.markSwipeHintShown(today)
        delay(SWIPE_HINT_MS)
        onVisible(false)
    }
}

/** Once a day, after the repertoire lands, drop cached posters for films that have left it (no future screening).
 *  See KinowoViewModel. */
@Composable
private fun PosterPurgeEffect(viewModel: KinowoViewModel, moviesLoaded: Boolean) {
    val context = LocalContext.current
    val clock = viewModel.clock
    LaunchedEffect(moviesLoaded) {
        if (moviesLoaded) viewModel.purgePostersIfNeeded(context, clock.today().toString())
    }
}

/** What the listing shows: the repertoire, and what the person has put away from it. */
private class Listing(val films: List<Film>, val hidden: Set<String>, val disabledCinemas: Set<String>)

/** The day carousel's scroll, and what a swipe reports: the day it committed to, and the one a release would. */
private class Carousel(
    val sharedScroll: LazyGridState,
    val onCommitDay: (DateFilter) -> Unit,
    val onPreviewDay: (DateFilter) -> Unit,
)

/** The grid area under the date bar: the loading, error or films state, and the floating search pill on a narrow screen.
 *
 *  The search field floats over the grid as a bottom capsule (mirrors the iOS `SearchBar`) rather than taking its own
 *  row. The grid is the haze source; the pill samples it through `hazeBlur`, so the cards blur and shift as they scroll
 *  under it. Bottom content padding keeps the last row clear of the pill. */
@Composable
private fun ListBody(
    viewModel: KinowoViewModel,
    content: ListContent,
    listing: Listing,
    carousel: Carousel,
    wide: Boolean,
    onOpenFilm: (String) -> Unit,
) {
    // Backdrop captured by `Modifier.hazeSource` (the grid) and sampled by the
    // floating search pill's `hazeBlur` to blur whatever scrolls under it.
    val hazeState = remember { HazeState() }
    Box(Modifier.fillMaxSize()) {
        Box(Modifier.fillMaxSize().hazeSource(hazeState)) {
            when (content) {
                ListContent.Loading -> LoadingState(stringResource(R.string.loading_repertoire))
                is ListContent.Failed -> ErrorState(content.message) { viewModel.reload() }
                ListContent.Films -> DayPages(viewModel, listing, carousel, gridBottomInset(wide), onOpenFilm)
            }
        }

        if (!wide) {
            FloatingSearchBar(
                value = viewModel.search,
                onValueChange = { viewModel.search = it },
                hazeState = hazeState,
                modifier = Modifier.align(Alignment.BottomCenter).imePadding(),
            )
        }
    }
}

/** No floating pill on wide screens (search is inline up top), so the grid only needs to clear it on narrow ones. */
private fun gridBottomInset(wide: Boolean): Dp = if (wide) 12.dp else SearchBarBottomInset

/** Centre overlays. The hint takes precedence over the momentary label so the two pills never stack on top of each
 *  other. */
@Composable
private fun BoxScope.CentreOverlay(hint: SwipeHint, tabLabel: String?) {
    if (hint == SwipeHint.Shown) {
        SwipeHintOverlay(Modifier.align(Alignment.Center))
    } else {
        tabLabel?.let { TabLabelOverlay(it, Modifier.align(Alignment.Center)) }
    }
}

/** System back closes the Filtry sheet (the user's "wyjść" gesture). The bare ModalBottomSheet doesn't intercept back
 *  in this window config, so layer an explicit handler over [showFilters] — see FilterSheetBackDismissTest. */
@OptIn(ExperimentalMaterial3Api::class)
@Composable
private fun FiltersSheetHost(
    viewModel: KinowoViewModel,
    films: List<Film>,
    showFilters: Boolean,
    sheetState: SheetState,
    onDismiss: () -> Unit,
) {
    BackHandler(enabled = showFilters, onBack = onDismiss)
    if (showFilters) {
        FiltersSheet(viewModel = viewModel, films = films, sheetState = sheetState, onDismiss = onDismiss)
    }
}

/** A finger-following carousel: the selected day's grid is centred; dragging horizontally
 *  reveals the wrap-around previous/next day and commits it on release. The revealed neighbour
 *  mirrors the centre's vertical scroll during the drag. Pulling it down reloads. */
@Composable
private fun DayPages(
    viewModel: KinowoViewModel,
    listing: Listing,
    carousel: Carousel,
    gridBottomInset: Dp,
    onOpenFilm: (String) -> Unit,
) {
    ReloadOnPull(viewModel) {
        DayCarousel(
            current = viewModel.dateFilter,
            sharedScroll = carousel.sharedScroll,
            onCommitDay = carousel.onCommitDay,
            onPreviewDay = carousel.onPreviewDay,
        ) { day, state, columnModifier ->
            val visible = viewModel.filmsFor(day, listing.films, listing.hidden, listing.disabledCinemas)
            // The mirror lands the new day at the SAME scroll the user was at; ScrollToTopOnChange
            // then eases that up to the top — so a swipe reads as "land where I was, then roll to
            // the top". An at-top switch is pinned flat by selectDayKeepingTopFlat, so this is a
            // no-op there and doesn't jump.
            if (day == viewModel.dateFilter) ScrollToTopOnChange(state, viewModel.dateFilter)
            // The per-card cinema label is always shown on the main listing — even when the filter
            // narrows to one cinema. Only the grouped-by-cinema section view (CinemaGrid) suppresses
            // it, since its section header already names the cinema. While a search shows every day,
            // the "All" page draws the days the search brought in lighter.
            CompositionLocalProvider(LocalOutsideDays provides viewModel.outsideDays(day)) {
                FilmsGrid(
                    films = visible,
                    state = state,
                    bottomInset = gridBottomInset,
                    showCinemaHeaders = true,
                    actions = FilmActions(open = onOpenFilm, hide = { viewModel.hide(it) }),
                    modifier = columnModifier,
                )
            }
        }
    }
}

/** Pull-to-refresh over [content]. The indicator is driven ONLY by a user pull — NOT by the background `isLoading`.
 *  Binding it to `isLoading` left it stuck: on a cold start the cache paints films instantly, so the PullToRefreshBox
 *  first composes while the automatic reload already has `isLoading == true`, and Material3's indicator, shown
 *  without a preceding pull gesture, never retracts. Here a pull flips `refreshing` true and the reload job's
 *  completion (join) flips it back — deterministic, no flow-conflation race. */
@OptIn(ExperimentalMaterial3Api::class)
@Composable
private fun ReloadOnPull(viewModel: KinowoViewModel, content: @Composable () -> Unit) {
    val refreshScope = rememberCoroutineScope()
    var refreshing by remember { mutableStateOf(false) }
    PullToRefreshBox(
        isRefreshing = refreshing,
        onRefresh = {
            refreshing = true
            refreshScope.launch {
                viewModel.reload().join()
                refreshing = false
            }
        },
    ) { content() }
}
