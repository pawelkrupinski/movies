package pl.kinowo.ui.city

import org.junit.Assert.assertEquals
import org.junit.Test

class GateStepTest {
    @Test
    fun aGrantedPermissionFromTheChoosersButtonSearchesEverywhere() {
        assertEquals(GateStep.ResolveAnywhere, GateStep.afterPermission(granted = true, locating = true, countryCode = "pl"))
        assertEquals(GateStep.ResolveAnywhere, GateStep.afterPermission(granted = true, locating = true, countryCode = null))
    }

    @Test
    fun aGrantedFirstLaunchPermissionSearchesTheGatesCountry() {
        assertEquals(GateStep.ResolveIn("de"), GateStep.afterPermission(granted = true, locating = false, countryCode = "de"))
    }

    @Test
    fun aRefusalOrNoCountryIsDenied() {
        assertEquals(GateStep.Denied, GateStep.afterPermission(granted = false, locating = true, countryCode = "pl"))
        assertEquals(GateStep.Denied, GateStep.afterPermission(granted = true, locating = false, countryCode = null))
    }

    @Test
    fun aNamedCountryShowsItsChooserWithoutAskingForLocation() {
        assertEquals(GateStep.ShowChooser, GateStep.opening(CityGateStart("de", locate = false), hasLocation = false))
        assertEquals(GateStep.ShowChooser, GateStep.opening(CityGateStart("de", locate = false), hasLocation = true))
    }

    @Test
    fun aFirstLaunchSearchesWhereLocationIsGrantedAndAsksWhereItIsNot() {
        assertEquals(GateStep.ResolveIn("pl"), GateStep.opening(CityGateStart("pl", locate = true), hasLocation = true))
        assertEquals(GateStep.AskPermission, GateStep.opening(CityGateStart("pl", locate = true), hasLocation = false))
    }

    @Test
    fun theLocateButtonSearchesOrAsks() {
        assertEquals(GateStep.ResolveAnywhere, GateStep.locateMe(hasLocation = true))
        assertEquals(GateStep.AskPermission, GateStep.locateMe(hasLocation = false))
    }
}
