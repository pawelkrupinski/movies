package pl.kinowo.ui.list

/** Whether the repertoire is being fetched. */
internal enum class Fetch { Running, Settled }

/** What the list screen's grid area shows: a first load, a failed one, or the films. */
internal sealed interface ListContent {
    data object Loading : ListContent
    data class Failed(val message: String) : ListContent
    data object Films : ListContent

    companion object {
        /** The loading and error states only stand in for an empty grid: films already shown stay shown. */
        fun of(fetch: Fetch, error: String?, filmCount: Int): ListContent = when {
            filmCount > 0 -> Films
            fetch == Fetch.Running -> Loading
            error != null -> Failed(error)
            else -> Films
        }
    }
}
