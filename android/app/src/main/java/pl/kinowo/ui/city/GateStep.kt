package pl.kinowo.ui.city

/** Whether the app may read the device's location. */
internal enum class LocationAccess { Granted, Missing }

/** Which attempt asked for it: the chooser's own "use my location" button, or the gate's first-launch one. */
internal enum class LocationAsk { ChooserButton, FirstLaunch }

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
        /** After the permission dialog answered. */
        fun afterPermission(access: LocationAccess, ask: LocationAsk, countryCode: String?): GateStep = when {
            access == LocationAccess.Missing -> Denied
            ask == LocationAsk.ChooserButton -> ResolveAnywhere
            countryCode != null -> ResolveIn(countryCode)
            else -> Denied
        }

        /** The gate opened on [start]. */
        fun opening(start: CityGateStart, access: LocationAccess): GateStep = when {
            !start.locate -> ShowChooser
            access == LocationAccess.Granted -> ResolveIn(start.countryCode)
            else -> AskPermission
        }

        /** The chooser's "use my location" button. */
        fun locateMe(access: LocationAccess): GateStep =
            if (access == LocationAccess.Granted) ResolveAnywhere else AskPermission
    }
}
