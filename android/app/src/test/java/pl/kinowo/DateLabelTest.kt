package pl.kinowo

import org.junit.Assert.assertEquals
import kotlinx.serialization.Serializable
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.contracts.SharedVectors
import pl.kinowo.model.DateLabel
import java.util.Locale

/**
 * Regression for the day header staying in the DEPLOYMENT's default
 * language after a visitor picks a different in-app language
 * (`UserPreferences.selectedLanguageTag`, independent of the selected
 * country) — the server's `DayShowings.label` is baked once and never
 * reflects that pick, so `Showings.kt` derives the label from
 * `DateLabel.format` instead. Mirrors `DateFormatter.scala`'s output
 * byte-for-byte for the languages this app ships.
 */
class DateLabelTest {

    // Language by language, weekday, month and the year suffix:
    // `test/resources/date-label.json`, which iOS's DateLabelTests, the server's DateFormatterSpec
    // and the web page's `formatDateLabel` read too.

    @Serializable
    private data class Vectors(val currentYear: Int, val cases: List<Case>) {
        @Serializable
        data class Case(val date: String, val labels: Map<String, String>)
    }

    @Test
    fun everyCaseOfTheSharedVectors() {
        val v = SharedVectors.load("date-label.json", Vectors.serializer())
        assertTrue(v.cases.isNotEmpty())
        for (case in v.cases) for ((language, label) in case.labels) {
            assertEquals("${case.date} in $language", label,
                DateLabel.format(case.date, Locale.forLanguageTag(language), v.currentYear))
        }
    }
}
