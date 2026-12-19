package pl.kinowo.ui

import org.junit.Assert.assertEquals
import org.junit.Test

class AppGateTest {
    @Test
    fun anUnsupportedVersionOutranksEverything() {
        assertEquals(AppGate.UpdateRequired("market://x"), AppGate.of("market://x", "poznan"))
        assertEquals(AppGate.UpdateRequired("market://x"), AppGate.of("market://x", null))
    }

    @Test
    fun noCityMeansTheCityGate() {
        assertEquals(AppGate.ChooseCity, AppGate.of(null, null))
    }

    @Test
    fun aChosenCityShowsItsRepertoire() {
        assertEquals(AppGate.Repertoire("poznan"), AppGate.of(null, "poznan"))
    }
}
