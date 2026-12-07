package pl.kinowo

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertNotNull
import org.junit.Assert.assertNull
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.model.Film
import pl.kinowo.model.FilmDetails
import pl.kinowo.model.Ratings
import pl.kinowo.net.LenientJson

/**
 * Replays recorded `/api/repertoire` + `/api/details` payloads through the
 * decoders, so a wire-shape drift (renamed field, changed nesting) fails here
 * rather than silently at runtime. Fixtures captured from the live endpoints.
 */
class JsonDecodingTest {
    @Test
    fun `lean repertoire decodes into Films with full showings`() {
        val films = LenientJson.decodeFromString<List<Film>>(recordedFixture("repertoire_sample.json"))
        assertTrue("expected a non-empty repertoire", films.isNotEmpty())
        val f = films.first()
        assertFalse("title should be non-blank", f.title.isBlank())
        // Year + genres ride on the lean listing so the card/detail can show
        // the same pills the web does.
        assertEquals(2026, f.releaseYear)
        assertEquals(listOf("Animacja", "Komedia", "Familijny"), f.genres)
        // The optional age-rating certificate decodes when the wire carries
        // it, and is null on films that omit the key (most non-UK titles).
        assertEquals("PG", f.ageRating)
        assertTrue(
            "expected at least one film with no age rating",
            films.any { it.ageRating == null },
        )
        // The listing carries the full showings tree (date → cinema → showtime).
        val day = f.showings.firstOrNull()
        assertNotNull("expected at least one day of showings", day)
        val cg = day!!.cinemas.firstOrNull()
        assertNotNull("expected at least one cinema group", cg)
        assertTrue("expected at least one showtime", cg!!.showtimes.isNotEmpty())
        assertTrue("showtime time should look like HH:MM", cg.showtimes.first().time.contains(":"))
    }

    @Test
    fun `a film with links but no scores decodes and draws rating-less pills`() {
        // repertoire_pending.json is what /api/repertoire writes for a new release (ApiRatingPendingSpec): an IMDb
        // page and a stored Filmweb page, no scores, plus the one additive key `filmwebRatingPending`.
        val ratings = LenientJson.decodeFromString<List<Film>>(recordedFixture("repertoire_pending.json")).single().ratings
        assertNull(ratings.imdb)
        assertNull(ratings.filmweb)
        assertEquals("https://www.imdb.com/title/tt7654321/", ratings.imdbURL)
        assertEquals("https://www.filmweb.pl/film/Przepis+na+swieta-2026-1", ratings.filmwebURL)
        assertEquals(true, ratings.filmwebRatingPending)
        assertTrue(ratings.imdbPending)
        assertTrue(ratings.filmwebPending)
        assertFalse("the ratings row must render for rating-less pills", ratings.isEmpty)
    }

    @Test
    fun `an absent pending key decodes as not pending`() {
        val ratings = LenientJson.decodeFromString<Ratings>("""{"imdb":7.0,"filmweb":6.5,"filmwebURL":"https://www.filmweb.pl/film/X-1"}""")
        assertFalse(ratings.filmwebRatingPending)
        assertEquals(7.0, ratings.imdb!!, 0.0)
    }

    @Test
    fun `a Filmweb search link or a rated source is not pending`() {
        val search = Ratings(filmwebURL = "https://www.filmweb.pl/search?query=X")
        assertFalse(search.filmwebPending)
        assertTrue(search.isEmpty)
        val rated = Ratings(imdb = 7.0, imdbURL = "https://www.imdb.com/title/tt1/", filmweb = 6.5,
            filmwebURL = "https://www.filmweb.pl/film/X-1", filmwebRatingPending = true)
        assertFalse(rated.imdbPending)
        assertFalse(rated.filmwebPending)
    }

    @Test
    fun `cinema links derive from the listing showings`() {
        val films = LenientJson.decodeFromString<List<Film>>(recordedFixture("repertoire_sample.json"))
        // At least one fixture film should have a cinema with a URL → a link.
        val withLinks = films.firstOrNull { it.cinemaLinks.isNotEmpty() }
        assertNotNull("expected a film with derivable cinema links", withLinks)
        val link = withLinks!!.cinemaLinks.first()
        assertFalse(link.cinema.isBlank())
        assertFalse(link.url.isBlank())
        // Links are deduped by cinema and sorted alphabetically.
        val cinemas = withLinks.cinemaLinks.map { it.cinema }
        assertEquals("links should be deduped by cinema", cinemas.distinct(), cinemas)
        assertEquals("links should be alpha-sorted by cinema", cinemas.sorted(), cinemas)
    }

    @Test
    fun `details payload decodes synopsis and trailer embed urls`() {
        val details = LenientJson.decodeFromString<List<FilmDetails>>(recordedFixture("details_sample.json"))
        assertTrue("expected a non-empty details payload", details.isNotEmpty())
        val withBoth = details.firstOrNull { !it.synopsis.isNullOrBlank() && it.trailerURLs.isNotEmpty() }
        assertNotNull("expected an entry with synopsis + trailers", withBoth)
        assertTrue(
            "trailer URLs should be ready-to-embed",
            withBoth!!.trailerURLs.all { it.contains("/embed/") || it.contains("player.vimeo") },
        )
    }

    // `/api/repertoire` serves each film's `searchTitles` (its original title and that title's
    // romanisation); a server that predates the key must still decode, with nothing to match.
    @Test
    fun `repertoire decodes searchTitles when present and none when absent`() {
        val films = LenientJson.decodeFromString<List<Film>>(
            """[{"title":"Zawieście czerwone latarnie","searchTitles":["大红灯笼高高挂","da hong deng long gao gao gua"]},{"title":"Older Server Film"}]""",
        )
        assertEquals(listOf("大红灯笼高高挂", "da hong deng long gao gao gua"), films[0].searchTitles)
        assertEquals(emptyList<String>(), films[1].searchTitles)
        assertTrue(films[0].matchesSearch("gao gao"))
        assertTrue(films[1].matchesSearch("older"))
    }

    @Test
    fun `details payload decodes the original title when present and null when absent`() {
        val details = LenientJson.decodeFromString<List<FilmDetails>>(recordedFixture("details_sample.json"))
        val byTitle = details.associateBy { it.title }
        // The backend only sends a distinct original title, so it's present on
        // some rows and absent (decoding to null) on others.
        assertEquals("The Magic Tree", byTitle["Drzewo Magii"]?.originalTitle)
        assertNull(byTitle["Film bez zwiastuna"]?.originalTitle)
    }

    /** A US listing exactly as the server writes it (`repertoire_us.json` is
     *  rendered and kept current by the web's `ApiRepertoireUsWireSpec`): an
     *  age-rating certificate, English day labels, US rating sites, and showtimes
     *  the US web prints on a 12-hour clock but the API keeps as `HH:mm`. */
    @Test
    fun `a US listing decodes its certificate, labels, ratings and 24-hour showtimes`() {
        val films = LenientJson.decodeFromString<List<Film>>(recordedFixture("repertoire_us.json"))
        assertEquals(1, films.size)
        val f = films.single()
        assertEquals("PG-13", f.ageRating)
        assertEquals(listOf("Wednesday 10 June", "Thursday 11 June"), f.showings.map { it.label })
        assertEquals(7.4, f.ratings.imdb!!, 0.0)
        assertEquals(68, f.ratings.metascore)
        assertEquals(91, f.ratings.rottenTomatoes)
        // Filmweb is Polish: no score and no link, so `RatingBadges` draws no FW pill.
        assertNull(f.ratings.filmweb)
        assertNull(f.ratings.filmwebURL)
        assertNull(f.posterURL)
        val slots = f.showings.flatMap { it.cinemas }.flatMap { it.showtimes }
        assertEquals(listOf("19:30", "00:05", "12:30"), slots.map { it.time })
        assertEquals(listOf("Theater 4", null, null), slots.map { it.room })
        assertEquals(listOf("https://tickets.example.com/b/1930", "https://tickets.example.com/b/0005", null), slots.map { it.bookingURL })
    }
}
