package pl.kinowo.ui.city

/** What the city gate does next, decided from the answers it holds (a permission answer, whether location is
 *  already granted, which country was named) and carried out by the gate. */
internal sealed interface GateStep {
    /** Search every country (the chooser's own "use my location" button). */
    data object ResolveAnywhere : GateStep

    /** Search the one country the gate is scoped to (the first-launch attempt). */
    data class ResolveIn(val countryCode: String) : GateStep

    /** The user named a country: the answer owed is that country's cities, not a location fix. */
    data object ShowChooser : GateStep

    /** Location is not granted yet: raise the permission dialog. */
    data object AskPermission : GateStep

    /** The permission was refused, or no country is known to scope a search to. */
    data object Denied : GateStep

    companion object {
        /** After the permission dialog answered. [locating] is only ever true for the chooser's own button. */
        fun afterPermission(granted: Boolean, locating: Boolean, countryCode: String?): GateStep = when {
            granted && locating -> ResolveAnywhere
            granted && countryCode != null -> ResolveIn(countryCode)
            else -> Denied
        }

        /** The gate opened on [start]. */
        fun opening(start: CityGateStart, hasLocation: Boolean): GateStep = when {
            !start.locate -> ShowChooser
            hasLocation -> ResolveIn(start.countryCode)
            else -> AskPermission
        }

        /** The chooser's "use my location" button. */
        fun locateMe(hasLocation: Boolean): GateStep = if (hasLocation) ResolveAnywhere else AskPermission
    }
}
