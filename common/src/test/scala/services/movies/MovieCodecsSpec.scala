package services.movies

import models.FilmId

import tools.SpecClock.given

import models.{CinemaShowing, Helios, Imdb, MovieRecord, Multikino, Showtime, Source, SourceData, TitleSearch, Tmdb, UkRoster, ShowtimesDigest}
import org.bson.{BsonDocument, BsonDocumentReader, BsonDocumentWriter}
import org.bson.codecs.{Codec, DecoderContext, EncoderContext}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.{Instant, LocalDateTime}
import services.movies.SingleCountryNormalizer.titleNormalizer
import services.resolution.TmdbBasis

/**
 * Round-trips `StoredMovieDto` through the codec registry to confirm:
 *
 * 1. Every domain field on `MovieRecord` survives the trip.
 * 2. `Map[Source, SourceData]` keyed by Source instances re-keys through
 *    `Source.displayName` and back — Cinema, Tmdb, Imdb all round-trip.
 * 3. Sparse SourceData (only the fields the source actually filled) doesn't
 *    pick up spurious None entries on decode.
 * 4. `Showtime.dateTime` round-trips through `LocalDateTimeCodec`.
 *
 * No Mongo connection is involved — the codec runs against an in-memory
 * `BsonDocument`. This is the storage shape's regression guardrail.
 */
class MovieCodecsSpec extends AnyFlatSpec with Matchers {

  private val codec: Codec[StoredMovieDto] = MovieCodecs.registry.get(classOf[StoredMovieDto])

  private def roundTrip(dto: StoredMovieDto): StoredMovieDto = {
    val out = new BsonDocument()
    codec.encode(new BsonDocumentWriter(out), dto, EncoderContext.builder().build())
    codec.decode(new BsonDocumentReader(out), DecoderContext.builder().build())
  }

  "MovieCodecs" should "round-trip every top-level MovieRecord field" in {
    val record = MovieRecord(
      imdbId            = Some("tt0000001"),
      imdbRating        = Some(7.5),
      metascore         = Some(80),
      filmwebUrl        = Some("https://www.filmweb.pl/film/Test-1900-1"),
      filmwebRating     = Some(7.2),
      rottenTomatoes    = Some(91),
      tmdbId            = Some(424242),
      tmdbBasis         = Some(TmdbBasis.DirectorWalk.toString),
      metacriticUrl     = Some("https://www.metacritic.com/movie/test"),
      rottenTomatoesUrl = Some("https://www.rottentomatoes.com/m/test")
    )
    val dto = StoredMovieDto.fromDomain("test|1900", record, Instant.parse("2026-05-17T10:00:00Z"))

    val decoded = roundTrip(dto)
    val back = StoredMovieDto.toDomain(decoded, titleNormalizer)
    // title/year are derived, not stored: year from the _id, title from
    // sourceData (here there are no cinema slots, so it falls back to the
    // _id's sanitized prefix — `displayTitle` then re-cases that all-lowercase
    // fallback, so "test" surfaces as "Test").
    back.title         shouldBe "Test"
    back.year          shouldBe Some(1900)
    back.record        shouldBe record
    decoded.updatedAt  shouldBe dto.updatedAt
  }

  /**
   * The resolution basis has to survive BOTH persistence paths, and it was
   * reaching neither: `StoredMovieDto` had no column for it and `MovieRecordPatch`
   * no field, so a basis lived only in the in-memory cache and vanished at the next
   * hydrate. The (since deleted) re-resolve-a-guess check read a missing basis as
   * "not a guess", so every restarted worker treated every row as
   * settled and the re-resolve-a-guess path could never fire — which is how
   * "Mistyczka" stayed pinned to another film's tmdbId, original title and Filmweb
   * URL. The round-trip above covers the whole-document write; this covers the
   * field-level `$set` that `updateIfPresent` uses.
   */
  it should "carry the resolution basis through a field-level update, not just a whole-document write" in {
    val before = MovieRecord(tmdbId = Some(1), tmdbBasis = Some(TmdbBasis.TitleOnly.toString))
    val after  = before.copy(tmdbId = Some(2), tmdbBasis = Some(TmdbBasis.DirectorWalk.toString))

    val patch = MovieRecordPatch.diff(before, after)
    patch.isEmpty                     shouldBe false
    patch.applyTo(before).tmdbBasis   shouldBe Some(TmdbBasis.DirectorWalk.toString)
    // And a basis that goes away is unset rather than left standing.
    MovieRecordPatch.diff(after, after.copy(tmdbBasis = None)).applyTo(after).tmdbBasis shouldBe None
  }

  /** `wikidataId` had the same gap the basis above did, one path along: it round-trips
   *  through the DTO, so a whole-document write persists it, but `MovieRecordPatch`
   *  carried no field — so the field-level `$set` path (`updateIfPresent`) silently
   *  dropped a change to it, and an out-of-band writer's value could neither land nor
   *  be cleared. Every other identity field on the record is diffed; this one was
   *  missed because nothing wrote it often enough to notice. */
  it should "carry a wikidataId change through a field-level update" in {
    val before = MovieRecord(tmdbId = Some(1))
    val after  = before.copy(wikidataId = Some("Q42"))

    MovieRecordPatch.diff(before, after).applyTo(before).wikidataId shouldBe Some("Q42")
    MovieRecordPatch.diff(after, before).applyTo(after).wikidataId  shouldBe None
  }

  it should "round-trip an all-None MovieRecord (sparse row)" in {
    val record = MovieRecord(imdbId = Some("tt0000002"))
    val dto = StoredMovieDto.fromDomain("sparse|", record, Instant.parse("2026-05-17T10:00:00Z"))

    val back = StoredMovieDto.toDomain(roundTrip(dto), titleNormalizer)
    back.year                      shouldBe None
    back.record.imdbId             shouldBe Some("tt0000002")
    back.record.imdbRating         shouldBe None
    back.record.metascore          shouldBe None
    back.record.filmwebUrl         shouldBe None
    back.record.filmwebRating      shouldBe None
    back.record.rottenTomatoes     shouldBe None
    back.record.tmdbId             shouldBe None
    back.record.metacriticUrl      shouldBe None
    back.record.rottenTomatoesUrl  shouldBe None
    back.record.data               shouldBe Map.empty
  }

  // The 2026-09-23 UK + US convergence failure: the depth guard's cache-only
  // `showtimeStartMinutes` (an `IArray[Int]`, i.e. `int[]`) has no BSON codec, so every
  // `upsert` / `replaceFilm` of a cache-stripped record threw "Can't find a codec for
  // class [I" — the merged Tosca/Carmen rows never reached Mongo, and the next settle
  // re-keyed them from the stale stored copy. The cache-only fields must not reach the
  // wire at all: the decoder ignores them, so writing them was never more than dead bytes.
  it should "write a cache-stripped slot without its cache-only showtime fields" in {
    val slot = SourceData(
      title     = Some("RBO Cinema Season 2026-27: Tosca"),
      showtimes = Seq(Showtime(LocalDateTime.of(2026, 10, 1, 19, 15), None, None, Nil), Showtime(LocalDateTime.of(2026, 10, 4, 14, 0), None, None, Nil))
    )
    val stripped = ShowtimesDigest.stripForCache(MovieRecord(data = Map[Source, SourceData](UkRoster("CurzonCinemaAldgate") -> slot)))
    stripped.data(UkRoster("CurzonCinemaAldgate")).showtimeStartMinutes.map(_.length) shouldBe Some(2)

    val movieDocument = new BsonDocument()
    codec.encode(new BsonDocumentWriter(movieDocument),
      StoredMovieDto.fromDomain("rbo cinema season 2026 27 tosca|1941", stripped, Instant.EPOCH), EncoderContext.builder().build())
    val wireSlot = movieDocument.getDocument("sourceData").getDocument(UkRoster("CurzonCinemaAldgate").displayName)
    wireSlot.getString("title").getValue shouldBe "RBO Cinema Season 2026-27: Tosca"
    wireSlot.containsKey("showtimeStartMinutes") shouldBe false
    wireSlot.containsKey("showtimesDigest")      shouldBe false

    val slotDocument = new BsonDocument()
    MovieCodecs.registry.get(classOf[StoredSlotDto]).encode(new BsonDocumentWriter(slotDocument),
      StoredSlotDto("f70ff0063afcb515|curzon", FilmId("f70ff0063afcb515"), UkRoster("CurzonCinemaAldgate").displayName,
        stripped.data(UkRoster("CurzonCinemaAldgate")), Instant.EPOCH), EncoderContext.builder().build())
    slotDocument.getDocument("slot").containsKey("showtimeStartMinutes") shouldBe false
  }

  it should "round-trip a Map[Source, SourceData] with mixed Source variants" in {
    val tmdbSlot = SourceData(originalTitle = Some("Test Original"))
    val imdbSlot = SourceData(synopsis = Some("imdb synopsis"))
    val cinemaSlot = SourceData(
      title          = Some("Test PL"),
      rawTitle       = Some("Kino bez barier: Test PL (AD)"),
      synopsis       = Some("cinema synopsis"),
      cast           = Seq("cast list"),
      director       = Seq("dir"),
      runtimeMinutes = Some(123),
      releaseYear    = Some(2025),
      countries      = Seq("Polska", "Francja"),
      posterUrl      = Some("https://example/poster.jpg"),
      filmUrl        = Some("https://example/film")
    )
    val record = MovieRecord(
      imdbId = Some("tt0000003"),
      data   = Map[Source, SourceData](Tmdb -> tmdbSlot, Imdb -> imdbSlot, Helios -> cinemaSlot)
    )
    val dto = StoredMovieDto.fromDomain("mixed|2025", record, Instant.EPOCH)

    val back = StoredMovieDto.toDomain(roundTrip(dto), titleNormalizer)
    back.record.data.keySet           shouldBe Set(Tmdb, Imdb, Helios)
    back.record.data(Tmdb)            shouldBe tmdbSlot
    back.record.data(Imdb)            shouldBe imdbSlot
    back.record.data(Helios)          shouldBe cinemaSlot
    back.record.data(Helios).rawTitle shouldBe Some("Kino bez barier: Test PL (AD)")
    back.record.cinemaData(Helios).countries shouldBe Seq("Polska", "Francja")
  }

  // The SourceData decode is hand-written (the encode is macro-derived), so a new
  // field must be added to BOTH sides or it silently vanishes on read. This guards
  // ageRating specifically — the PL e2e can't, since no PL source carries one.
  it should "round-trip a cinema slot's ageRating certificate" in {
    val slot   = SourceData(title = Some("Cineworld film"), ageRating = Some("12A"))
    val record = MovieRecord(data = Map[Source, SourceData](Helios -> slot))
    val back   = StoredMovieDto.toDomain(roundTrip(StoredMovieDto.fromDomain("cert|2026", record, Instant.EPOCH)), titleNormalizer)
    back.record.data(Helios).ageRating shouldBe Some("12A")
    back.record.ageRating              shouldBe Some("12A")
  }

  it should "round-trip the Tmdb slot's title-search evidence, a film no search returned included" in {
    val searches = Seq(TitleSearch("osiemipol", Some(1), 0), TitleSearch("fellini", None, 3))
    val record   = MovieRecord(data = Map[Source, SourceData](Tmdb -> SourceData(title = Some("Osiem i pół"), titleSearches = searches)))
    val back = StoredMovieDto.toDomain(roundTrip(StoredMovieDto.fromDomain("osiemipol|1963", record, Instant.EPOCH)), titleNormalizer)
    back.record.data(Tmdb).titleSearches shouldBe searches
  }

  it should "round-trip the Tmdb slot's enrichment-language stamp" in {
    // The stamp is what lets the reaper spot a slot frozen in another deployment's
    // language; if it doesn't survive Mongo, every row looks stale forever.
    val slot   = SourceData(title = Some("Der Super Mario Galaxy Film"),
                            genres = Seq("Animation", "Abenteuer"), language = Some("de-DE"))
    val record = MovieRecord(data = Map[Source, SourceData](Tmdb -> slot))
    val dto    = StoredMovieDto.fromDomain("mario|2026", record, Instant.EPOCH)

    val back = StoredMovieDto.toDomain(roundTrip(dto), titleNormalizer)
    back.record.data(Tmdb).language shouldBe Some("de-DE")
    back.record.data(Tmdb)          shouldBe slot
  }

  it should "decode a pre-stamp row's Tmdb slot as an unstamped language" in {
    // Every row written before the stamp existed lacks the key — it must read back
    // as None (which the reaper reads as the legacy pl-PL), not blow up the decode.
    val raw    = new BsonDocument()
    val dto    = StoredMovieDto.fromDomain("legacy|2025",
      MovieRecord(data = Map[Source, SourceData](Tmdb -> SourceData(genres = Seq("Komedia")))), Instant.EPOCH)
    codec.encode(new BsonDocumentWriter(raw), dto, EncoderContext.builder().build())
    raw.getDocument("sourceData").getDocument(Tmdb.displayName).containsKey("language") shouldBe false

    StoredMovieDto.toDomain(roundTrip(dto), titleNormalizer).record.data(Tmdb).language shouldBe None
  }

  it should "round-trip Showtimes including dateTime, room, format" in {
    val showtimes = Seq(
      Showtime(LocalDateTime.of(2026, 5, 17, 19, 30), Some("https://example/booking/1"), Some("Sala 1"), List("2D", "NAP")),
      Showtime(LocalDateTime.of(2026, 5, 17, 21, 0),  None,                              None,           Nil)
    )
    val slot = SourceData(showtimes = showtimes)
    val record = MovieRecord(data = Map[Source, SourceData](Multikino -> slot))
    val dto = StoredMovieDto.fromDomain("st|2026", record, Instant.EPOCH)

    val back = StoredMovieDto.toDomain(roundTrip(dto), titleNormalizer)
    val decodedShowtimes = back.record.data(Multikino).showtimes
    decodedShowtimes              should have size 2
    decodedShowtimes.head         shouldBe showtimes.head
    decodedShowtimes(1).dateTime  shouldBe showtimes(1).dateTime
    decodedShowtimes(1).bookingUrl shouldBe None
    decodedShowtimes(1).format    shouldBe Nil
  }

  it should "drop unknown sub-document keys on decode (legacy / deprecated Source displayName)" in {
    // Simulate a row whose `sourceData` sub-document contains a key Source.byDisplayName
    // doesn't know (e.g. a cinema removed from `Cinema.all`). The current
    // decoder dropped these silently; this confirms the new path matches.
    val raw = new BsonDocument()
    val outerCodec = codec
    val tmdbSlot = SourceData(originalTitle = Some("Known"))
    val dto = StoredMovieDto.fromDomain("k|2025",
      MovieRecord(data = Map[Source, SourceData](Tmdb -> tmdbSlot)), Instant.EPOCH)
    outerCodec.encode(new BsonDocumentWriter(raw), dto, EncoderContext.builder().build())

    // Inject an unknown source into the encoded document.
    val sourceDataDocument = raw.getDocument("sourceData")
    sourceDataDocument.put("DeprecatedCinema", new BsonDocument().append("title",
      org.bson.BsonString("legacy slot")))

    val decoded = outerCodec.decode(new BsonDocumentReader(raw), DecoderContext.builder().build())
    val back = StoredMovieDto.toDomain(decoded, titleNormalizer)
    back.record.data.keySet shouldBe Set(Tmdb)
  }

  it should "drop a legacy bare-Cinema slot that a per-title CinemaShowing slot supersedes" in {
    // A film re-scraped after the per-title split (847f555f) carries the new
    // CinemaShowing(cinema, titleKey) slot, but a pre-split bare "Multikino" key
    // still lingers in the Mongo sub-document with the same showtimes. The two
    // render as twin slots on /debug and double-count `cinemaSlots`. Decode must
    // collapse them to the single canonical per-title slot.
    val showtimes = Seq(Showtime(LocalDateTime.of(2026, 6, 28, 17, 5), None, Some("Sala 11"), List("2D", "NAP")))
    val perTitle  = titleNormalizer.slotKey(Multikino, "Dzień objawienia")
    val slot      = SourceData(title = Some("Dzień objawienia"), showtimes = showtimes)
    val record    = MovieRecord(data = Map[Source, SourceData](
      perTitle -> slot,
      Tmdb     -> SourceData(title = Some("Dzień objawienia"))))
    val raw = new BsonDocument()
    codec.encode(new BsonDocumentWriter(raw),
      StoredMovieDto.fromDomain("dzienobjawienia|2026", record, Instant.EPOCH), EncoderContext.builder().build())
    // Inject the lingering legacy bare-Cinema slot (the duplicate) under "Multikino".
    val sourceData = raw.getDocument("sourceData")
    sourceData.put(Multikino.displayName, sourceData.get(perTitle.displayName))

    val back = StoredMovieDto.toDomain(codec.decode(new BsonDocumentReader(raw), DecoderContext.builder().build()), titleNormalizer)
    back.record.data.keySet          shouldBe Set(perTitle, Tmdb)
    back.record.cinemaSlots.map(_._1) shouldBe Seq(perTitle)  // exactly one cinema slot — no bare duplicate
  }

  it should "keep a lone bare-Cinema slot that has no per-title sibling (dormant legacy row)" in {
    // No CinemaShowing slot for the cinema → the bare slot is the only one, not a
    // duplicate, so it survives decode untouched (re-keyed on its next scrape).
    val record = MovieRecord(data = Map[Source, SourceData](Helios -> SourceData(title = Some("Legacy"))))
    val back = StoredMovieDto.toDomain(roundTrip(StoredMovieDto.fromDomain("legacy|2026", record, Instant.EPOCH)), titleNormalizer)
    back.record.data.keySet shouldBe Set(Helios)
  }

  it should "round-trip the tmdbNoMatch conclusion marker when set" in {
    val record = MovieRecord(imdbId = Some("tt0000004"), tmdbAttempt = Some(models.TmdbAttempt.Legacy))
    val back = StoredMovieDto.toDomain(roundTrip(StoredMovieDto.fromDomain("conc|2025", record, Instant.EPOCH)), titleNormalizer)
    back.record.tmdbNoMatch shouldBe true
  }

  // `detailPending` held a film out of the old TMDB stage until its venue page landed; the identity
  // projection never sets it, and documents written before may still carry one.
  it should "decode a document still carrying the retired detailPending flag" in {
    val record = MovieRecord(tmdbId = Some(7), data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Legacy"))))
    val raw = new BsonDocument()
    codec.encode(new BsonDocumentWriter(raw), StoredMovieDto.fromDomain("legacy|2025", record, Instant.EPOCH), EncoderContext.builder().build())
    raw.put("detailPending", org.bson.BsonBoolean.TRUE)
    val back = StoredMovieDto.toDomain(codec.decode(new BsonDocumentReader(raw), DecoderContext.builder().build()), titleNormalizer)
    back.record shouldBe record
  }

  it should "read a legacy tmdbNoMatch flag as a no-match attempt on unknown inputs, which the next look retries" in {
    val record = MovieRecord(data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Legacy"))))
    val raw = new BsonDocument()
    codec.encode(new BsonDocumentWriter(raw), StoredMovieDto.fromDomain("legacy|2025", record, Instant.EPOCH), EncoderContext.builder().build())
    raw.put("tmdbNoMatch", org.bson.BsonBoolean.TRUE)   // a document written before attempts were recorded
    val back = StoredMovieDto.toDomain(codec.decode(new BsonDocumentReader(raw), DecoderContext.builder().build()), titleNormalizer)
    back.record.tmdbAttempt shouldBe Some(models.TmdbAttempt.Legacy)
    back.record.tmdbNoMatch shouldBe true
    // …and the flag itself is never written back.
    val again = new BsonDocument()
    codec.encode(new BsonDocumentWriter(again), StoredMovieDto.fromDomain("legacy|2025", back.record, Instant.EPOCH), EncoderContext.builder().build())
    // The DTO codec writes an absent Option as `null`, which decodes as None again;
    // what matters is that no `true` ever goes back out.
    Option(again.get("tmdbNoMatch")).forall(_.isNull) shouldBe true
    again.get("tmdbAttempt").isDocument shouldBe true
  }

  it should "default tmdbNoMatch to false on a legacy document that lacks it" in {
    val record = MovieRecord(data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Legacy"))))
    val raw = new BsonDocument()
    codec.encode(new BsonDocumentWriter(raw), StoredMovieDto.fromDomain("legacy|2025", record, Instant.EPOCH), EncoderContext.builder().build())
    raw.remove("tmdbNoMatch")  // a document written before the field existed
    val back = StoredMovieDto.toDomain(codec.decode(new BsonDocumentReader(raw), DecoderContext.builder().build()), titleNormalizer)
    back.record.tmdbNoMatch shouldBe false
  }

  it should "round-trip retainedSynopses (kept after a cinema's slot was pruned)" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](Tmdb -> SourceData(synopsis = Some("tmdb"))),
      retainedSynopses = Map[Source, String](Multikino -> "long retained blurb", Helios -> "short")
    )
    val back = StoredMovieDto.toDomain(roundTrip(StoredMovieDto.fromDomain("ret|2025", record, Instant.EPOCH)), titleNormalizer)
    back.record.retainedSynopses shouldBe Map[Source, String](Multikino -> "long retained blurb", Helios -> "short")
  }

  it should "decode a legacy document with no retainedSynopses field to an empty map" in {
    val record = MovieRecord(data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Legacy"))))
    val raw = new BsonDocument()
    codec.encode(new BsonDocumentWriter(raw), StoredMovieDto.fromDomain("legret|2025", record, Instant.EPOCH), EncoderContext.builder().build())
    raw.remove("retainedSynopses")  // a document written before the field existed
    val back = StoredMovieDto.toDomain(codec.decode(new BsonDocumentReader(raw), DecoderContext.builder().build()), titleNormalizer)
    back.record.retainedSynopses shouldBe Map.empty
  }

  it should "decode a migrated document whose embedded sourceData was retired to an empty map" in {
    // Once a film's slots reach `movie_slots`, the 2026-07 slot migration
    // `$unset` `sourceData` outright — the field is absent, not empty. Decoding it
    // as a required Map threw `Missing field: sourceData`, which killed the whole
    // `MovieRepository` keyset batch (corpus scan "incomplete") and aborted every
    // staging fold whose group loaded such a row, stranding newcomers in
    // `pending_movies` for good.
    val record = MovieRecord(imdbId = Some("tt0000099"),
      data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Migrated"))))
    val raw = new BsonDocument()
    codec.encode(new BsonDocumentWriter(raw),
      StoredMovieDto.fromDomain("migrated|2026", record, Instant.EPOCH), EncoderContext.builder().build())
    raw.remove("sourceData")  // exactly what the slot migration leaves behind

    val back = StoredMovieDto.toDomain(codec.decode(new BsonDocumentReader(raw), DecoderContext.builder().build()), titleNormalizer)
    back.record.data   shouldBe Map.empty
    back.record.imdbId shouldBe Some("tt0000099")
  }

  it should "drop a retainedSynopses key for an unknown (legacy) Source displayName on decode" in {
    val record = MovieRecord(
      data = Map[Source, SourceData](Tmdb -> SourceData(title = Some("Known"))),
      retainedSynopses = Map[Source, String](Multikino -> "kept")
    )
    val raw = new BsonDocument()
    codec.encode(new BsonDocumentWriter(raw), StoredMovieDto.fromDomain("retunk|2025", record, Instant.EPOCH), EncoderContext.builder().build())
    raw.getDocument("retainedSynopses").put("DeprecatedCinema", new org.bson.BsonString("orphan"))
    val back = StoredMovieDto.toDomain(codec.decode(new BsonDocumentReader(raw), DecoderContext.builder().build()), titleNormalizer)
    back.record.retainedSynopses shouldBe Map[Source, String](Multikino -> "kept")
  }

  // ── Derived title/year (no longer stored) ─────────────────────────────────

  it should "derive the display title from sourceData (dominant cinema form), not a stored field" in {
    val id = s"${titleNormalizer.sanitize("Drzewo magii")}|2026"
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("Drzewo Magii")),  // over-capitalised
      Helios    -> SourceData(title = Some("Drzewo magii")),
      Tmdb      -> SourceData(title = Some("Drzewo magii"))   // canonical casing
    ))
    val back = StoredMovieDto.toDomain(roundTrip(StoredMovieDto.fromDomain(id, record, Instant.EPOCH)), titleNormalizer)
    back.title shouldBe "Drzewo magii"
    back.year  shouldBe Some(2026)
  }

  it should "recover year=None from an _id with an empty year suffix" in {
    val id = s"${titleNormalizer.sanitize("Some Event")}|"
    val record = MovieRecord(data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Some Event"))))
    StoredMovieDto.toDomain(roundTrip(StoredMovieDto.fromDomain(id, record, Instant.EPOCH)), titleNormalizer).year shouldBe None
  }

  it should "derive a title that sanitizes back to the _id prefix (no re-keying churn)" in {
    // The derived title must recompute to the SAME documentId, or a later upsert
    // would orphan the row under a new _id.
    val id = s"${titleNormalizer.sanitize("Top Gun: Maverick")}|2022"
    val record = MovieRecord(data = Map[Source, SourceData](
      Multikino -> SourceData(title = Some("Top Gun: Maverick")),
      Helios    -> SourceData(title = Some("TOP GUN MAVERICK"))
    ))
    val back = StoredMovieDto.toDomain(roundTrip(StoredMovieDto.fromDomain(id, record, Instant.EPOCH)), titleNormalizer)
    back.title                           shouldBe "Top Gun: Maverick"  // ladder picks punct+mixed-case
    titleNormalizer.sanitize(back.title) shouldBe id.split('|').head
  }

  it should "ignore stale top-level title/year columns on a legacy document (back-compat decode)" in {
    // Existing prod documents still carry the now-dropped `title`/`year` columns.
    // The codec must decode them without error, and `toDomain` must derive from
    // sourceData + the _id, NOT trust the stale (order-dependent) columns.
    val id = s"${titleNormalizer.sanitize("Wonka")}|2023"
    val record = MovieRecord(data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Wonka"))))
    val raw = new BsonDocument()
    codec.encode(new BsonDocumentWriter(raw), StoredMovieDto.fromDomain(id, record, Instant.EPOCH), EncoderContext.builder().build())
    raw.put("title", new org.bson.BsonString("STALE PINNED TITLE"))
    raw.put("year",  new org.bson.BsonInt32(1999))

    val back = StoredMovieDto.toDomain(codec.decode(new BsonDocumentReader(raw), DecoderContext.builder().build()), titleNormalizer)
    back.title shouldBe "Wonka"     // from sourceData, not the stale column
    back.year  shouldBe Some(2023)  // from the _id, not the stale column
  }

  // The `_id` is the permanent FilmId and the lookup key is its own field (see FilmId):
  // a retitled row keeps its id and reads back under the NEW key; a document written
  // before keys were stored has none, and its `_id` is its key.
  "the key field" should "carry the lookup key apart from the id, so a retitle keeps the id" in {
    val record = MovieRecord(tmdbId = Some(7), data = Map(Multikino -> SourceData(title = Some("Zaproszenie"), releaseYear = Some(2022))))
    val dto    = StoredMovieDto.fromDomain("f0123456789abcdef", "zaproszenie|2022", record, Instant.EPOCH)
    val back   = StoredMovieDto.toDomain(roundTrip(dto), titleNormalizer)
    back.id                    shouldBe FilmId("f0123456789abcdef")
    back.year                  shouldBe Some(2022)
    back.key(titleNormalizer)  shouldBe "zaproszenie|2022"
    // Retitled: same document id, a new key — the year now comes from the key.
    val retitled = StoredMovieDto.toDomain(roundTrip(dto.copy(key = Some("zaproszenie|2023"))), titleNormalizer)
    retitled.id   shouldBe back.id
    retitled.year shouldBe Some(2023)
  }

  it should "read a document written before keys were stored as keyed by its _id" in {
    val raw = new BsonDocument()
    codec.encode(new BsonDocumentWriter(raw), StoredMovieDto.fromDomain("legacykey|2021", MovieRecord(), Instant.EPOCH), EncoderContext.builder().build())
    raw.remove("key")
    val back = StoredMovieDto.toDomain(codec.decode(new BsonDocumentReader(raw), DecoderContext.builder().build()), titleNormalizer)
    back.id   shouldBe FilmId("legacykey|2021")
    back.year shouldBe Some(2021)
    back.key(titleNormalizer) shouldBe "legacykey|2021"
  }
  // The slot decode streams off the reader rather than building a BsonDocument first,
  // so every legacy wire shape a stored slot can carry is pinned here field by field.
  it should "read every legacy slot shape the way it always has" in {
    val wire = BsonDocument.parse(
      """{ "title": "Tytuł", "rawTitle": null, "originalTitle": 42, "synopsis": "",
        |  "cast": "Anna Kowalska, , Jan Nowak ", "director": ["Agnieszka Holland"],
        |  "countries": "", "genres": null,
        |  "runtimeMinutes": 97, "releaseYear": "2021",
        |  "showtimes": [ { "dateTime": { "$date": "2026-09-30T18:00:00Z" }, "bookingUrl": "https://b/1",
        |                   "room": "Sala 3", "format": ["2D", "NAP"] } ],
        |  "titleSearches": "not a list",
        |  "showtimesDigest": "cache-only", "showtimeStartMinutes": [1, 2],
        |  "retired": { "nested": [ { "deep": 1 } ] } }""".stripMargin)
    val decoded = MovieCodecs.registry.get(classOf[SourceData]).decode(new BsonDocumentReader(wire), DecoderContext.builder().build())
    decoded shouldBe SourceData(
      title = Some("Tytuł"), synopsis = Some(""),
      cast = Seq("Anna Kowalska", "Jan Nowak"), director = Seq("Agnieszka Holland"),
      runtimeMinutes = Some(97),
      showtimes = Seq(Showtime(decoded.showtimes.head.dateTime, Some("https://b/1"), Some("Sala 3"), List("2D", "NAP"))))
    decoded.showtimes should have size 1

    val sparse = BsonDocument.parse("""{ "showtimes": null, "titleSearches": [ { "titleKey": "k", "rival": 0, "rivals": 2 } ] }""")
    val back = MovieCodecs.registry.get(classOf[SourceData]).decode(new BsonDocumentReader(sparse), DecoderContext.builder().build())
    back shouldBe SourceData(titleSearches = Seq(TitleSearch("k", None, 2)))
  }
}
