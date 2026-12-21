package pl.kinowo.ui.common

import kotlinx.serialization.Serializable
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.contracts.SharedVectors
import java.util.Locale

/**
 * Locks the IMDb / Filmweb pill score format. The bug this guards: a
 * whole-number score (7.0) used to render "7" because the old `trimNum`
 * dropped the decimal for integers — out of step with web + iOS, which always
 * show one decimal.
 */
class RatingFormatTest {

    @Serializable
    private data class Vectors(val cases: List<Case>) {
        @Serializable
        data class Case(val score: Double, val text: String)
    }

    // `test/resources/rating-score.json`, which iOS's RatingFormatTests and the web's CardFormatSpec read too.
    @Test
    fun `every case of the shared vectors`() {
        val v = SharedVectors.load("rating-score.json", Vectors.serializer())
        assertTrue(v.cases.isNotEmpty())
        for (case in v.cases) assertEquals("${case.score}", case.text, oneDecimal(case.score))
    }

    @Test
    fun `uses a dot separator even under a comma-decimal locale`() {
        val previous = Locale.getDefault()
        try {
            Locale.setDefault(Locale.forLanguageTag("pl-PL"))
            assertEquals("7.0", oneDecimal(7.0))
        } finally {
            Locale.setDefault(previous)
        }
    }
}
