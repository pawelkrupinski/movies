package pl.kinowo.ui.list

/** What the list screen's grid area shows: a first load, a failed one, or the films. */
internal sealed interface ListContent {
    data object Loading : ListContent
    data class Failed(val message: String) : ListContent
    data object Films : ListContent

    companion object {
        /** The loading and error states only stand in for an empty grid: films already shown stay shown. */
        fun of(isLoading: Boolean, error: String?, hasFilms: Boolean): ListContent = when {
            isLoading && !hasFilms -> Loading
            error != null && !hasFilms -> Failed(error)
            else -> Films
        }
    }
}
