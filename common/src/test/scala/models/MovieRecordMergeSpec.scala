package models

import tools.SpecClock.given

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime
import scala.util.Random
import tools.ThePoint.thePoint

class MovieRecordMergeSpec extends AnyFlatSpec with Matchers {

  private def slot(
    poster:    String,
    showtimes: Seq[Showtime] = Seq.empty
  ): SourceData = SourceData(
    posterUrl = Some(poster),
    showtimes = showtimes
  )

  private def at(d: String): Showtime = Showtime(LocalDateTime.parse(d), bookingUrl = None)

  private val canonical = MovieRecord(
    imdbId        = Some(ImdbId("tt1")),
    imdbRating    = Some(8.0),
    metascore     = Some(75),
    tmdbId        = Some(TmdbId(42)),
    data = Map[Source, SourceData](
      Multikino -> slot("m.jpg").copy(title = Some("Foo"), releaseYear = Some(2024)),
      Tmdb      -> SourceData(originalTitle = Some("Canonical"))
    )
  )
  private val victim = MovieRecord(
    imdbId        = Some(ImdbId("tt-stale")),
    imdbRating    = Some(1.0),
    metascore     = None,
    tmdbId        = Some(TmdbId(42)),
    data = Map[Source, SourceData](
      Helios -> slot("h.jpg").copy(title = Some("Foo")),
      Tmdb   -> SourceData(originalTitle = Some("Stale"))
    )
  )

  "union" should "keep all enrichment fields from canonical" in {
    val merged = MovieRecordMerge.union(canonical, victim)
    thePoint {
      merged.imdbId        shouldBe Some("tt1")
      merged.imdbRating    shouldBe Some(8.0)
      merged.metascore     shouldBe Some(75)
      merged.originalTitle shouldBe Some("Canonical")
      merged.tmdbId        shouldBe Some(42)
    }
  }

  // The cross-language flap: the union base (canonical) is the lowest-canonicalRank
  // row, which can be a freshly-resolved translation duplicate — same tmdbId, no
  // ratings yet — while the VICTIM is the already-rated sibling. The base-only copy
  // dropped the victim's scores until a later refresh re-fetched them. Each
  // enrichment field must fall back to the victim when the canonical lacks it.
  it should "fall back to the victim's enrichment fields when the canonical lacks them" in {
    val unratedBase = MovieRecord(
      tmdbId = Some(TmdbId(42)),
      data = Map[Source, SourceData](Helios -> slot("h.jpg").copy(title = Some("Disclosure Day")))
    )
    val rated = MovieRecord(
      imdbId = Some(ImdbId("tt15047880")), imdbRating = Some(6.8), metascore = Some(74),
      rottenTomatoes = Some(80), filmwebRating = Some(5.9),
      filmwebUrl = Some("fw"), metacriticUrl = Some("mc"), rottenTomatoesUrl = Some("rt"),
      tmdbId = Some(TmdbId(42)), wikidataId = Some(WikidataId("Q117736936")),
      data = Map[Source, SourceData](Multikino -> slot("m.jpg").copy(title = Some("Dzień objawienia")))
    )
    val merged = MovieRecordMerge.union(unratedBase, rated)
    thePoint {
      merged.imdbId            shouldBe Some("tt15047880")
      merged.imdbRating        shouldBe Some(6.8)
      merged.metascore         shouldBe Some(74)
      merged.rottenTomatoes    shouldBe Some(80)
      merged.filmwebRating     shouldBe Some(5.9)
      merged.filmwebUrl        shouldBe Some("fw")
      merged.metacriticUrl     shouldBe Some("mc")
      merged.rottenTomatoesUrl shouldBe Some("rt")
      merged.wikidataId        shouldBe Some("Q117736936")
    }
  }

  it should "preserve each row's per-cinema title and release year on the merged record" in {
    val merged = MovieRecordMerge.union(canonical, victim)
    thePoint {
      merged.cinemaData.keySet                    shouldBe Set(Multikino, Helios)
      merged.cinemaData(Multikino).title          shouldBe Some("Foo")
      merged.cinemaData(Multikino).releaseYear    shouldBe Some(2024)
      merged.cinemaData(Helios).title             shouldBe Some("Foo")
      merged.cinemaData(Helios).releaseYear       shouldBe None
    }
  }

  // Disjoint cinemas: each cinema's slot lands intact, no merging needed.
  it should "carry both rows' cinemaShowings entries when the cinemas don't overlap" in {
    val merged = MovieRecordMerge.union(canonical, victim)
    thePoint {
      merged.cinemaData.keySet           shouldBe Set(Multikino, Helios)
      merged.cinemaData(Multikino).posterUrl shouldBe Some("m.jpg")
      merged.cinemaData(Helios).posterUrl    shouldBe Some("h.jpg")
    }
  }

  // Same-cinema collision: this is the regression case
  // (`DiabelPradaEndToEndSpec`) — a cinema reports the same film under two
  // variant titles in the same tick (regular + Ukrainian dub at CinemaCity
  // Poznań Plaza), both resolve to the same tmdbId, and the identity-gate
  // fold collides their slots. The canonical's metadata wins (its
  // filmUrl/poster are anchored to the primary variant), but the showtimes
  // are unioned so no per-cinema schedule data is lost. Old right-bias
  // behaviour silently dropped one of the two schedules.
  it should "union showtimes, and settle the metadata the same way whichever row leads" in {
    val canonicalSlot = slot("canon.jpg", showtimes = Seq(at("2026-05-16T18:00"), at("2026-05-16T20:00")))
    val victimSlot    = slot("victim.jpg", showtimes = Seq(at("2026-05-16T22:30")))
    val a = canonical.copy(data = canonical.data + ((Multikino: Source) -> canonicalSlot))
    val b = victim.copy(data    = victim.data    + ((Multikino: Source) -> victimSlot))

    val merged = MovieRecordMerge.union(a, b)

    thePoint {
      merged.cinemaData.keySet shouldBe Set(Multikino, Helios)
      merged.cinemaData(Multikino).showtimes.map(_.dateTime) shouldBe Seq(
        LocalDateTime.parse("2026-05-16T18:00"),
        LocalDateTime.parse("2026-05-16T20:00"),
        LocalDateTime.parse("2026-05-16T22:30")
      )
      // The surviving poster comes from the two SLOTS, not from which row is the
      // canonical one — so swapping the rows can't swap the answer.
      MovieRecordMerge.union(b, a).cinemaData(Multikino).posterUrl shouldBe
        merged.cinemaData(Multikino).posterUrl
    }
  }

  // Dedup: a showtime present in both slots (e.g., a session that survived
  // a cinema's daily refresh) should only appear once in the union.
  it should "deduplicate showtimes when merging two same-cinema slots" in {
    val shared = at("2026-05-16T18:00")
    val a = canonical.copy(data = canonical.data + ((Multikino: Source) -> slot("canon.jpg", showtimes = Seq(shared, at("2026-05-16T20:00")))))
    val b = victim.copy(data    = victim.data    + ((Multikino: Source) -> slot("victim.jpg", showtimes = Seq(shared, at("2026-05-16T22:30")))))

    val merged = MovieRecordMerge.union(a, b)

    thePoint {
      merged.cinemaData(Multikino).showtimes.size shouldBe 3
    }
  }

  // ── Order-dependent phantom screening (the "screenings error") ────────────
  //
  // Kino Nowe Horyzonty surfaces the SAME physical screening (Werdykt,
  // 2026-06-11 12:00) under two `op.s?id=` film pages, so the two showtimes
  // carry the SAME dateTime but DIFFERENT bookingUrls (per-event ticket
  // links). The plain `.distinct` keyed on the whole Showtime treated them as
  // two distinct sessions, so the union kept both — a phantom duplicate whose
  // surviving order (and thus which booking link rendered first) flipped with
  // scrape/merge order. A screening is identified by (dateTime, room, format);
  // bookingUrl is a per-source link, not part of its identity.
  private def withBooking(d: String, booking: String): Showtime =
    Showtime(LocalDateTime.parse(d), bookingUrl = Some(booking))

  it should "collapse a screening reported twice with different bookingUrls into one (order-independent)" in {
    val early = at("2026-06-11T10:00")
    // Same dateTime, two different per-event booking links.
    val dupA  = withBooking("2026-06-11T12:00", "https://nh/bilet.s?eventId=194388")
    val dupB  = withBooking("2026-06-11T12:00", "https://nh/bilet.s?eventId=193538")

    def merge(first: Showtime, second: Showtime): Seq[Showtime] = {
      val a = canonical.copy(data = canonical.data + ((Multikino: Source) -> slot("a.jpg", showtimes = Seq(early, first))))
      val b = victim.copy(data    = victim.data    + ((Multikino: Source) -> slot("b.jpg", showtimes = Seq(second))))
      MovieRecordMerge.union(a, b).cinemaData(Multikino).showtimes
    }

    val forward = merge(dupA, dupB)
    val reverse = merge(dupB, dupA)

    // The phantom duplicate is gone: one 10:00 + one 12:00.
    thePoint {
      forward.map(_.dateTime) shouldBe Seq(
        LocalDateTime.parse("2026-06-11T10:00"),
        LocalDateTime.parse("2026-06-11T12:00")
      )
      // And the result — including which bookingUrl survives — is identical
      // regardless of merge order.
      forward shouldBe reverse
    }
  }

  it should "settle five screenings with two collisions to one deduped slot, whatever the split + order" in {
    // The forward/reverse case above proves order-independence for one collision
    // across two showtimes. But `dedupShowtimes` picks each screening's surviving
    // bookingUrl with `groupBy(identity).minBy(rank)` and re-sorts by time, fed by
    // `canonicalSlot.showtimes ++ victimSlot.showtimes` — so the real exposure is
    // how FIVE screenings (two of them duplicate-identity pairs carrying different
    // booking links) partition across the two rows and order WITHIN each row. A
    // single forward/reverse pair can't cover that. Shuffle all five, split them
    // every which way, and assert the deduped slot — times AND surviving links —
    // is one fixed value across orders.
    val unique = withBooking("2026-06-11T10:00", "https://nh/bilet.s?id=u")
    // 12:00 reported twice with different per-event links; "eventA" < "eventB" so
    // `rank` (non-empty first, then lowest URL) keeps eventA.
    val noonA  = withBooking("2026-06-11T12:00", "https://nh/bilet.s?id=eventA")
    val noonB  = withBooking("2026-06-11T12:00", "https://nh/bilet.s?id=eventB")
    // 14:00 likewise; "c1" < "c2" keeps c1.
    val twoA   = withBooking("2026-06-11T14:00", "https://nh/bilet.s?id=c1")
    val twoB   = withBooking("2026-06-11T14:00", "https://nh/bilet.s?id=c2")
    val all    = Seq(unique, noonA, noonB, twoA, twoB)

    def deduped(first: Seq[Showtime], second: Seq[Showtime]): Seq[Showtime] = {
      val a = canonical.copy(data = canonical.data + ((Multikino: Source) -> slot("a.jpg", showtimes = first)))
      val b = victim.copy(data    = victim.data    + ((Multikino: Source) -> slot("b.jpg", showtimes = second)))
      MovieRecordMerge.union(a, b).cinemaData(Multikino).showtimes
    }

    val expected = Seq(unique, noonA, twoA)   // one per physical screening, lowest-URL link wins, time-sorted

    // 10 shuffles × every split point of the shuffled five → varies both the
    // partition across rows and the concatenation order into `dedupShowtimes`.
    thePoint {
      (0 until 10).foreach { seed =>
        val shuffled = new Random(seed).shuffle(all)
        (0 to shuffled.size).foreach { splitAt =>
          val (first, second) = shuffled.splitAt(splitAt)
          withClue(s"seed=$seed split=$splitAt first=${first.map(_.bookingUrl)} second=${second.map(_.bookingUrl)}\n") {
            deduped(first, second) shouldBe expected
          }
        }
      }
    }
  }

  it should "keep the longest retained synopsis per source, order-independently" in {
    val a = canonical.copy(retainedSynopses = Map[Source, String](
      Multikino -> "krótki", Helios -> "helios dłuższy zachowany opis"))
    val b = victim.copy(retainedSynopses = Map[Source, String](
      Multikino -> "multikino znacznie dłuższy zachowany opis", Tmdb -> "tmdb"))

    val expected = Map[Source, String](
      Multikino -> "multikino znacznie dłuższy zachowany opis",  // b's is longer
      Helios    -> "helios dłuższy zachowany opis",
      Tmdb      -> "tmdb")
    thePoint {
      MovieRecordMerge.union(a, b).retainedSynopses shouldBe expected
      MovieRecordMerge.union(b, a).retainedSynopses shouldBe expected
    }
  }

  // ── Parallel screenings must survive dedup (Helios premiere data-loss) ──────
  //
  // A premiere opened in several halls at the SAME time shares (dateTime, room,
  // format) — room is None because the hall isn't scraped — but each hall is a
  // distinct Helios `/screen/<uuid>`. Keying dedup on (dateTime, room, format)
  // alone collapsed all of them into ONE, silently deleting real sessions.
  it should "NOT collapse parallel same-time screenings that carry distinct per-screening booking ids (Helios halls)" in {
    val u = "https://bilety.helios.pl/screen/"
    val halls = Seq(
      Showtime(LocalDateTime.parse("2026-06-22T20:00"), Some(u + "18f0aa64-dfb9-472d-be3d-473b157a2b5f"), room = None, format = List("2D", "NAP")),
      Showtime(LocalDateTime.parse("2026-06-22T20:00"), Some(u + "1e82ba32-f924-4d98-aa55-142e32f455e6"), room = None, format = List("2D", "NAP")),
      Showtime(LocalDateTime.parse("2026-06-22T20:00"), Some(u + "3924f840-7224-4fc6-892c-5779857c6dac"), room = None, format = List("2D", "NAP"))
    )
    // FAILS before the fix (collapsed to 1); after, all three halls survive.
    thePoint {
      MovieRecordMerge.dedupShowtimes(halls).size shouldBe 3
    }
  }

  it should "still collapse one screening reported under several per-event ticket links (aggregator default)" in {
    // Kino Nowe Horyzonty / bilety24: distinct URLs, SAME screening → one survives.
    val one = Seq(
      withBooking("2026-06-22T20:00", "https://nh/bilet.s?eventId=194388"),
      withBooking("2026-06-22T20:00", "https://nh/bilet.s?eventId=193538")
    )
    thePoint {
      MovieRecordMerge.dedupShowtimes(one).size shouldBe 1
    }
  }

  // ── Two rows owning a slot under the SAME source ────────────────────────────
  //
  // The "Backrooms. Bez wyjścia" genre flip (Poland convergence, 2026-08-14):
  // Cinema City lists the film twice — as itself and as "… - wersja rozszerzona"
  // — under two chain film ids whose detail payloads disagree on the genre
  // (`categoriesAttributes` "horror" vs "thriller"). Both editions resolve to the
  // same TMDB film, so the rows fold; both carry a slot under the SAME
  // `CinemaCityChain` source, and the fold has to reconcile them. Keeping the
  // canonical row's slot wholesale made the survivor depend on WHICH row was
  // tmdbId-bearing when the fold fired — pure arrival order — so the corpus came
  // out `Thriller` on one pass and `Horror` on the next.
  private def chainSlot(genre: String, title: String) =
    SourceData(title = Some(title), genres = Seq(genre))

  /** The slot two rows of one film fold to, each holding its own under the chain. */
  private def foldedSlot(first: SourceData, second: SourceData): SourceData =
    MovieRecordMerge.unionAll(Seq(
      MovieRecord(tmdbId = Some(TmdbId(7)), data = Map[Source, SourceData](CinemaCityChain -> first)),
      MovieRecord(tmdbId = Some(TmdbId(7)), data = Map[Source, SourceData](CinemaCityChain -> second))
    )).data(CinemaCityChain)

  private val horror   = chainSlot("Horror", "Backrooms. Bez wyjścia")
  private val thriller = chainSlot("Thriller", "Backrooms. Bez wyjścia - wersja rozszerzona")

  "two rows owning a slot under the same source" should
    "fold to the same slot whichever row the merge starts from" in {
    thePoint {
      foldedSlot(horror, thriller).genres shouldBe foldedSlot(thriller, horror).genres
    }
  }

  it should "keep every field either side published, not just the starting row's" in {
    val listing = SourceData(title = Some("Backrooms. Bez wyjścia"), genres = Seq("Horror"))
    val detail  = SourceData(runtimeMinutes = Some(98), countries = Seq("USA"))
    thePoint {
      Seq(foldedSlot(listing, detail), foldedSlot(detail, listing)).foreach { merged =>
        merged.genres         shouldBe Seq("Horror")
        merged.runtimeMinutes shouldBe Some(98)
        merged.countries      shouldBe Seq("USA")
      }
    }
  }

  // Found by the e2e re-scrape idempotency guard after the slots were settled across
  // all rows at once: a source held by ONE row was rebuilt through the slot merge,
  // whose showtime dedup re-sorts, so an identical re-scrape read as a changed slot
  // and the row folded again. A lone slot is not a disagreement to settle.
  "unionAll" should "pass a source held by one row through untouched, showtime order included" in {
    val later   = models.Showtime(java.time.LocalDateTime.of(2026, 9, 8, 21, 0), None)
    val earlier = models.Showtime(java.time.LocalDateTime.of(2026, 9, 8, 18, 0), None)
    val slot    = SourceData(title = Some("Diuna"), showtimes = Seq(later, earlier))
    val row     = MovieRecord(tmdbId = Some(TmdbId(1)), data = Map[Source, SourceData](Helios -> slot))
    val other   = MovieRecord(data = Map[Source, SourceData](Multikino -> SourceData(title = Some("Diuna"))))
    thePoint {
      MovieRecordMerge.unionAll(Seq(row, other)).data(Helios).showtimes shouldBe Seq(later, earlier)
      MovieRecordMerge.unionAll(Seq(row)).data(Helios) should be theSameInstanceAs slot
    }
  }

  "merging two Tmdb slots" should "keep every listing title's search, the better-ranked one where both measured it, in any order" in {
    val a = SourceData(title = Some("Diuna"), titleSearches = Seq(TitleSearch("diuna", Some(2), 1), TitleSearch("dune", Some(1), 0)))
    val b = SourceData(title = Some("Diuna"), titleSearches = Seq(TitleSearch("diuna", Some(1), 1)))
    val want = Seq(TitleSearch("diuna", Some(1), 1), TitleSearch("dune", Some(1), 0))
    thePoint {
      MovieRecordMerge.mergeSlots(Seq(a, b)).titleSearches shouldBe want
      MovieRecordMerge.mergeSlots(Seq(b, a)).titleSearches shouldBe want
    }
  }

  "sortShowtimes" should "order showings exactly as sorting by the whole key on every comparison did" in {
    val random = new Random(20261001L)
    val base   = LocalDateTime.of(2026, 10, 1, 12, 0)
    def showing = Showtime(base.plusMinutes(random.nextInt(6) * 30L).plusSeconds(if (random.nextInt(4) == 0) random.nextInt(60).toLong else 0L),
      Option.when(random.nextBoolean())(s"https://b/${random.nextInt(3)}"), Option.when(random.nextBoolean())(s"Sala ${random.nextInt(3)}"),
      List.fill(random.nextInt(3))(Seq("2D", "NAP", "IMAX", "3D")(random.nextInt(4))))
    thePoint {
      (1 to 500).foreach { _ =>
        val showtimes = Vector.fill(random.nextInt(40))(showing)
        MovieRecordMerge.sortShowtimes(showtimes) shouldBe
          showtimes.sortBy(s => (s.dateTime.toString, s.room.getOrElse(""), s.format.mkString(","), s.bookingUrl.getOrElse("")))
      }
    }
  }
}
