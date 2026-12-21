package pl.kinowo.ui.common

import kotlinx.serialization.Serializable
import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.contracts.SharedVectors

/** The runtime pill's text ([formatRuntime]), held to `test/resources/runtime-format.json`, which
 *  iOS's RuntimeFormatTests and the web's CardFormatSpec read too. */
class RuntimeFormatTest {

    @Serializable
    private data class Vectors(val cases: List<Case>) {
        @Serializable
        data class Case(val minutes: Int, val text: String)
    }

    @Test
    fun everyCaseOfTheSharedVectors() {
        val v = SharedVectors.load("runtime-format.json", Vectors.serializer())
        assertTrue(v.cases.isNotEmpty())
        for (case in v.cases) assertEquals("${case.minutes} minutes", case.text, formatRuntime(case.minutes))
    }
}
