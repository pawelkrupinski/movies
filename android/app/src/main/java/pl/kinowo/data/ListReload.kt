package pl.kinowo.data

import pl.kinowo.net.KinowoApi

/** What a conditional list fetch asks a repository to do: the decision, apart from doing it. */
internal sealed interface ListReload<out T> {
    /** A 304: what is held is current. */
    data object NotModified : ListReload<Nothing>

    /** A 200: [items] replace what is held, and [lastModified] is the validator to keep with them. */
    data class Replaced<T>(val items: List<T>, val lastModified: String?) : ListReload<T>

    /** Neither a 304 nor a body: nothing to apply, and the reload does not count as having happened. */
    data object NoBody : ListReload<Nothing>

    companion object {
        fun <T> of(fetched: KinowoApi.Fetched<T>): ListReload<T> {
            if (fetched.notModified) return NotModified
            val items = fetched.items ?: return NoBody
            return Replaced(items, fetched.lastModified)
        }
    }
}
