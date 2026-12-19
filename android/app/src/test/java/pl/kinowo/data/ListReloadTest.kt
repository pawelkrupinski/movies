package pl.kinowo.data

import org.junit.Assert.assertEquals
import org.junit.Test
import pl.kinowo.net.KinowoApi

/** What a conditional list fetch asks of its repository, decided on the fetched value alone. */
class ListReloadTest {

    @Test
    fun aNotModifiedFetchIsNotModifiedWhateverItCarries() {
        assertEquals(ListReload.NotModified, ListReload.of(KinowoApi.Fetched<String>(null, "lm", notModified = true)))
    }

    @Test
    fun aBodyReplacesWithItsValidator() {
        assertEquals(
            ListReload.Replaced(listOf("a"), "lm"),
            ListReload.of(KinowoApi.Fetched(listOf("a"), "lm", notModified = false)),
        )
    }

    @Test
    fun noBodyAndNoNotModifiedIsNothingToApply() {
        assertEquals(ListReload.NoBody, ListReload.of(KinowoApi.Fetched<String>(null, null, notModified = false)))
    }
}
