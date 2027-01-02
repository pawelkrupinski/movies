package pl.kinowo.ui.list

import org.junit.Assert.assertEquals
import org.junit.Test

class ListContentTest {
    @Test
    fun anEmptyGridShowsItsLoadingOrItsError() {
        assertEquals(ListContent.Loading, ListContent.of(Fetch.Running, error = null, filmCount = 0))
        assertEquals(ListContent.Loading, ListContent.of(Fetch.Running, error = "boom", filmCount = 0))
        assertEquals(ListContent.Failed("boom"), ListContent.of(Fetch.Settled, error = "boom", filmCount = 0))
    }

    @Test
    fun filmsAlreadyShownStayShownWhateverTheReloadDoes() {
        assertEquals(ListContent.Films, ListContent.of(Fetch.Running, error = null, filmCount = 3))
        assertEquals(ListContent.Films, ListContent.of(Fetch.Settled, error = "boom", filmCount = 3))
        assertEquals(ListContent.Films, ListContent.of(Fetch.Settled, error = null, filmCount = 0))
    }
}
