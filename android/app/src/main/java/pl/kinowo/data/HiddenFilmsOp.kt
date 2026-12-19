package pl.kinowo.data

/** One local hiddenFilms edit waiting to reach the server — see
 *  [SyncPrefs.pendingHiddenFilmsOps]. [token] is the persisted form, the same
 *  `hide:`/`unhide:`/`clear` tokens iOS stores for its `HiddenFilmsChange`. */
sealed interface HiddenFilmsOp {
    val token: String

    data class Hide(val title: String) : HiddenFilmsOp { override val token get() = "hide:$title" }
    data class Unhide(val title: String) : HiddenFilmsOp { override val token get() = "unhide:$title" }
    data object Clear : HiddenFilmsOp { override val token get() = "clear" }

    companion object {
        fun fromToken(token: String): HiddenFilmsOp? = when {
            token == "clear" -> Clear
            token.startsWith("hide:") -> Hide(token.removePrefix("hide:"))
            token.startsWith("unhide:") -> Unhide(token.removePrefix("unhide:"))
            else -> null
        }
    }
}
