package pl.kinowo.filter

/** The "Ukryte filmy" card's list: the hidden titles in alphabetical order, narrowed by a case-insensitive substring
 *  search. Shares its shape with iOS `HiddenFilmsFilter`. */
object HiddenFilmsFilter {
    fun matching(hidden: Set<String>, query: String): List<String> {
        val needle = query.trim()
        return hidden.sortedWith(String.CASE_INSENSITIVE_ORDER).filter { needle.isEmpty() || it.contains(needle, ignoreCase = true) }
    }
}
