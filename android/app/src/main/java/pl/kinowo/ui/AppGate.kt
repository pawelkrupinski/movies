package pl.kinowo.ui

/** Which screen the app shows: the gates in front of the repertoire, in order. */
internal sealed interface AppGate {
    /** The server no longer serves this version: the update screen and nothing else. */
    data class UpdateRequired(val storeUrl: String) : AppGate

    /** No city chosen yet: the city gate resolves one. */
    data object ChooseCity : AppGate

    /** A city is chosen: the repertoire, scoped to it. */
    data class Repertoire(val city: String) : AppGate

    companion object {
        /** The update gate sits in front of the city gate and the repertoire alike. */
        fun of(updateStoreUrl: String?, city: String?): AppGate = when {
            updateStoreUrl != null -> UpdateRequired(updateStoreUrl)
            city == null -> ChooseCity
            else -> Repertoire(city)
        }
    }
}
