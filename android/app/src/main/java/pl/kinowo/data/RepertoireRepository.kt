package pl.kinowo.data

import pl.kinowo.runCatchingCancellable
import kotlinx.coroutines.flow.MutableStateFlow
import kotlinx.coroutines.flow.StateFlow
import kotlinx.coroutines.flow.asStateFlow
import pl.kinowo.filter.WARSAW
import pl.kinowo.filter.prunedPastShowings
import pl.kinowo.model.Film
import pl.kinowo.net.KinowoApi
import pl.kinowo.net.RepertoireApi
import java.time.Instant
import java.time.ZoneId

/**
 * Owns the repertoire payload + its freshness bookkeeping — the Android
 * counterpart of iOS `RepertoireStore`. Network and cache live here; the
 * ViewModel layers the per-screen filter state on top of [films].
 */
class RepertoireRepository(
    private val api: RepertoireApi,
    private val cache: JsonListCache<Film>,
) {
    private val _films = MutableStateFlow<List<Film>>(emptyList())
    val films: StateFlow<List<Film>> = _films.asStateFlow()

    private val _isLoading = MutableStateFlow(false)
    val isLoading: StateFlow<Boolean> = _isLoading.asStateFlow()

    private val _error = MutableStateFlow<String?>(null)
    val error: StateFlow<String?> = _error.asStateFlow()

    // The city whose repertoire `films` currently holds, or null before the
    // first successful load OR while an actual city switch (see [reload]) has
    // dropped it. Anything that must read the right city's films (e.g. a deep
    // link's film lookup) waits for this to equal the target slug — null is
    // just another shade of "not yet" alongside the wrong slug, so clearing it
    // mid-switch is safe.
    private val _loadedCity = MutableStateFlow<String?>(null)
    val loadedCity: StateFlow<String?> = _loadedCity.asStateFlow()

    private val freshness = ReloadFreshness()

    /** Paint cached data instantly on cold start (before the network call). */
    fun loadCachedData() {
        if (_films.value.isEmpty()) {
            cache.load()?.let { _films.value = it }
        }
    }

    suspend fun reload(citySlug: String, now: Instant) {
        dropOutgoingCity(citySlug)
        _isLoading.value = true
        _error.value = null
        try {
            // A superseded reload (city switch) is cancelled, not a failure: runCatchingCancellable rethrows it.
            runCatchingCancellable { applied(api.fetchRepertoire(citySlug, cache.lastModifiedFor(citySlug)), citySlug, now) }
                .onFailure { _error.value = it.message ?: it.toString() }
        } finally {
            _isLoading.value = false
        }
    }

    /** An actual city switch (not a same-city refresh — foreground restale,
     *  pull-to-refresh, `onResume`'s `reloadIfStale`): drop the OUTGOING
     *  city's films so the grid shows the loading state instead of the
     *  previous city's list while this fetch is in flight. `JsonListCache`
     *  is single-slot (unlike iOS's per-city `RepertoireCache`), so there's
     *  no warm on-disk copy of the NEW city to repaint from instantly —
     *  this always waits on the network fetch. */
    private fun dropOutgoingCity(citySlug: String) {
        val loaded = _loadedCity.value
        if (loaded != null && loaded != citySlug) {
            _films.value = emptyList()
            _loadedCity.value = null
        }
    }

    private fun applied(result: KinowoApi.Fetched<Film>, citySlug: String, now: Instant) {
        when (val reload = ListReload.of(result)) {
            // 304: `films` already holds this city's data (the conditional
            // header is city-bound, so a 304 only comes back for the same
            // city). Mark it loaded so a deep link can proceed.
            ListReload.NotModified -> {
                _loadedCity.value = citySlug
                freshness.markReloaded(now)
            }
            is ListReload.Replaced -> {
                _films.value = reload.items
                _loadedCity.value = citySlug
                freshness.markReloaded(now)
                cache.save(citySlug, reload.items, reload.lastModified)
            }
            ListReload.NoBody -> Unit
        }
    }

    suspend fun reloadIfStale(citySlug: String, now: Instant) {
        if (freshness.isFresh(now)) return
        reload(citySlug, now)
    }

    /** Local-only: drop screenings now in the past and re-sort cinemas by
     *  earliest remaining slot. Cheap to run on resume between fetches. [zone]
     *  is the selected country's local zone so a London show drops on London
     *  time, not Warsaw. */
    fun pruneStaleShowings(now: Instant, zone: ZoneId = WARSAW) {
        val pruned = _films.value.prunedPastShowings(now, zone)
        if (pruned != _films.value) _films.value = pruned
    }
}
