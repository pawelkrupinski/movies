package pl.kinowo.ui.city

import org.junit.Assert.assertEquals
import org.junit.Test

class GateStepTest {
    @Test
    fun aGrantedPermissionFromTheChoosersButtonSearchesEverywhere() {
        assertEquals(GateStep.ResolveAnywhere, GateStep.afterPermission(LocationAccess.Granted, LocationAsk.ChooserButton, countryCode = "pl"))
        assertEquals(GateStep.ResolveAnywhere, GateStep.afterPermission(LocationAccess.Granted, LocationAsk.ChooserButton, countryCode = null))
    }

    @Test
    fun aGrantedFirstLaunchPermissionSearchesTheGatesCountry() {
        assertEquals(GateStep.ResolveIn("de"), GateStep.afterPermission(LocationAccess.Granted, LocationAsk.FirstLaunch, countryCode = "de"))
    }

    @Test
    fun aRefusalOrNoCountryIsDenied() {
        assertEquals(GateStep.Denied, GateStep.afterPermission(LocationAccess.Missing, LocationAsk.ChooserButton, countryCode = "pl"))
        assertEquals(GateStep.Denied, GateStep.afterPermission(LocationAccess.Granted, LocationAsk.FirstLaunch, countryCode = null))
    }

    @Test
    fun aNamedCountryShowsItsChooserWithoutAskingForLocation() {
        assertEquals(GateStep.ShowChooser, GateStep.opening(CityGateStart("de", locate = false), LocationAccess.Missing))
        assertEquals(GateStep.ShowChooser, GateStep.opening(CityGateStart("de", locate = false), LocationAccess.Granted))
    }

    @Test
    fun aFirstLaunchSearchesWhereLocationIsGrantedAndAsksWhereItIsNot() {
        assertEquals(GateStep.ResolveIn("pl"), GateStep.opening(CityGateStart("pl", locate = true), LocationAccess.Granted))
        assertEquals(GateStep.AskPermission, GateStep.opening(CityGateStart("pl", locate = true), LocationAccess.Missing))
    }

    @Test
    fun theLocateButtonSearchesOrAsks() {
        assertEquals(GateStep.ResolveAnywhere, GateStep.locateMe(LocationAccess.Granted))
        assertEquals(GateStep.AskPermission, GateStep.locateMe(LocationAccess.Missing))
    }
}
