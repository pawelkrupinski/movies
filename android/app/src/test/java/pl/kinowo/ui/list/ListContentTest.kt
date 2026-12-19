package pl.kinowo.ui.list

import org.junit.Assert.assertEquals
import org.junit.Test

class ListContentTest {
    @Test
    fun anEmptyGridShowsItsLoadingOrItsError() {
        assertEquals(ListContent.Loading, ListContent.of(isLoading = true, error = null, hasFilms = false))
        assertEquals(ListContent.Loading, ListContent.of(isLoading = true, error = "boom", hasFilms = false))
        assertEquals(ListContent.Failed("boom"), ListContent.of(isLoading = false, error = "boom", hasFilms = false))
    }

    @Test
    fun filmsAlreadyShownStayShownWhateverTheReloadDoes() {
        assertEquals(ListContent.Films, ListContent.of(isLoading = true, error = null, hasFilms = true))
        assertEquals(ListContent.Films, ListContent.of(isLoading = false, error = "boom", hasFilms = true))
        assertEquals(ListContent.Films, ListContent.of(isLoading = false, error = null, hasFilms = false))
    }
}
