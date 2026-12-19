package pl.kinowo.auth

import kotlinx.serialization.Serializable
import org.junit.Assert.assertEquals
import org.junit.Test
import pl.kinowo.contracts.SharedVectors
import java.io.IOException

/** The language decisions StateSyncService dispatches on, as plain values. */
class LanguageSettlementTest {

    // `test/resources/language-settlement.json`, which the web and iOS read too, so the three clients settle alike.
    @Serializable
    private data class Vectors(val cases: List<Case>) {
        @Serializable
        data class Case(
            val why: String,
            val account: String?,
            val local: String?,
            val adoptOnly: Boolean,
            val pending: String?,
            val settlement: String,
        )
    }

    private fun name(settlement: LanguageSettlement): String = when (settlement) {
        is LanguageSettlement.Push -> "push"
        is LanguageSettlement.Adopt -> "adopt"
        LanguageSettlement.Keep -> "keep"
    }

    @Test
    fun everyCaseOfTheSharedVectors() {
        val cases = SharedVectors.load("language-settlement.json", Vectors.serializer()).cases
        for (c in cases) {
            assertEquals(c.why, c.settlement, name(languageSettlement(c.account, c.local, c.adoptOnly, c.pending)))
        }
    }

    @Test
    fun aPushCarriesThePickOwedElseThisDevicesAndAnAdoptTheAccounts() {
        assertEquals(LanguageSettlement.Push("pl"), languageSettlement("de", "es", false, "pl"))
        assertEquals(LanguageSettlement.Push("es"), languageSettlement(null, "es", false, null))
        assertEquals(LanguageSettlement.Adopt("de"), languageSettlement("de", "es", false, null))
    }

    @Test
    fun aPushLandsOnlyWhenNothingNewerIsOwedAndIsRefusedOnlyWhileStillOwed() {
        val refused = LanguagePushRefused(400)
        assertEquals(LanguagePushOutcome.Landed, languagePushOutcome(null, "es", "es", pickedMeanwhile = false))
        assertEquals(LanguagePushOutcome.Superseded, languagePushOutcome(null, "es", "es", pickedMeanwhile = true))
        assertEquals(LanguagePushOutcome.Superseded, languagePushOutcome(null, "es", "de", pickedMeanwhile = false))
        assertEquals(LanguagePushOutcome.Refused, languagePushOutcome(refused, "es", "es", pickedMeanwhile = true))
        assertEquals(LanguagePushOutcome.Unconfirmed, languagePushOutcome(refused, "es", "de", pickedMeanwhile = true))
        assertEquals(LanguagePushOutcome.Unconfirmed, languagePushOutcome(IOException("offline"), "es", "es", pickedMeanwhile = false))
    }

    @Test
    fun aPickBackToTheAccountsValueIsOwedOnlyWhileAPushIsOnTheWire() {
        assertEquals(LocalPickRoute.AlreadyHeld, localPickRoute("de", "de", pushOnTheWire = false))
        assertEquals(LocalPickRoute.Owed, localPickRoute("de", "de", pushOnTheWire = true))
        assertEquals(LocalPickRoute.Owed, localPickRoute("es", "de", pushOnTheWire = false))
        assertEquals(LocalPickRoute.Owed, localPickRoute("de", null, pushOnTheWire = false))
    }
}
