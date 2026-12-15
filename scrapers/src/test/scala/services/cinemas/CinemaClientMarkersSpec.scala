package services.cinemas

import org.scalatest.matchers.should.Matchers
import org.scalatest.flatspec.AnyFlatSpec
import tools.GetOnlyHttpFetch
import services.cinemas.common.CinemaClientMarkers

import java.time.LocalDate

/**
 * The /uptime client markers are derived from the live `CinemaScraperCatalog`:
 * a cinema is "shared:<Client>" when more than one cinema uses that client class,
 * "custom:<Client>" when it's bespoke. Building the real catalog here means a new
 * cinema (or a client that flips from bespoke to reused, or vice versa) is
 * reclassified automatically — and this spec catches a marker that stops matching
 * reality. Construction touches no network (clients only store the http ref), so
 * a throwing stub suffices.
 */
class CinemaClientMarkersSpec extends AnyFlatSpec with Matchers {

  private val stubHttp = new GetOnlyHttpFetch {
    def get(url: String): String = throw new UnsupportedOperationException(s"no network in this spec ($url)")
  }
  private val catalog = new CinemaScraperCatalog(stubHttp, models.VenueClock.fixedOn(LocalDate.of(2026, 6, 10)), tools.SpecClock.Pinned)
  private val markers = CinemaClientMarkers.markers(catalog.all)
  private val sourceUrls = CinemaClientMarkers.sourceUrls(catalog.all)

  "client markers" should "cover every cinema in the catalog" in {
    val cinemas = catalog.all.map(_.cinema.displayName).toSet
    markers.keySet shouldBe cinemas
  }

  it should "mark a widely-reused platform client as shared, naming the client" in {
    // FilmwebShowtimesClient still backs the venues Filmweb hasn't been migrated
    // off (Kino Zachęta and DKF Politechnika) — more than one, so shared.
    markers("Kino Zachęta") shouldBe "shared:FilmwebShowtimesClient"
    // Kino Studyjne Kadr was migrated off Filmweb onto the reusable VisualTicket
    // platform client; only one cinema uses it so far, so it's a custom marker.
    markers("Kino Studyjne Kadr") shouldBe "custom:VisualTicketClient"
  }

  it should "mark a bespoke single-cinema client as custom, naming the client" in {
    // RialtoClient is used by exactly one cinema (Kino Rialto, Poznań).
    markers("Kino Rialto") shouldBe "custom:RialtoClient"
  }

  it should "treat the multi-venue chains (Helios / Cinema City) as shared" in {
    markers("Helios Posnania") shouldBe "shared:HeliosClient"
    markers("Cinema City Poznań Plaza") shouldBe "shared:CinemaCityScraper"
  }

  // Końskie's culture centre is ONE cinema read off two biletyna pages; the
  // marker names the platform client behind it, not the combinator joining them.
  it should "name the client behind a venue read off several listings" in {
    markers("Koneckie Centrum Kultury") shouldBe "shared:BiletynaClient"
  }

  it should "derive shared vs custom purely from the catalog's per-client cinema count" in {
    // By `clientName`, the name a marker carries: a venue read off several listings, or a chain of sources
    // (`FirstAnsweringScraper`), names the client behind it.
    val counts = catalog.all.groupBy(_.clientName).view.mapValues(_.size).toMap
    markers.foreach { case (cinema, tag) =>
      val Array(kind, client) = tag.split(":", 2)
      val expected = if (counts(client) > 1) "shared" else "custom"
      withClue(s"$cinema -> $tag: ") { kind shouldBe expected }
    }
  }

  "source URLs" should "give a Filmweb-backed venue its /cinema/-<id> fallback link" in {
    // The PURE catalog map carries the no-network `/cinema/-<id>` fallback; the
    // worker upgrades it to the canonical `/showtimes/<City>/<Name>-<id>` at boot
    // (SourceUrlResolution, covered in FilmwebShowtimesClientSpec).
    sourceUrls("Kino Zachęta") shouldBe "https://www.filmweb.pl/cinema/-2405"
  }

  it should "link an own-site-migrated venue (Kino Tatry) to its own repertoire page" in {
    // Tatry left Filmweb for its own WordPress site, so its source link is the
    // venue's homepage (which carries the whole current slate), not a
    // /cinema/-<id> Filmweb fallback.
    sourceUrls("Kino Tatry") shouldBe "https://kinotatrylodz.pl/"
  }

  it should "link KinoPort to GCSW's own site, not the Filmweb source that went empty" in {
    // KinoPort was pulled back off Filmweb (id 1735 serves `[]` on every date)
    // onto GCSW's own repertoire post. The /uptime link must follow it, so a
    // white bar is one click from the page that proves the venue IS screening.
    // GCSW's homepage rather than a cinema sub-page: it links the current
    // repertoire post, and every stabler-looking candidate 404s or 302s to a
    // stale post (see KinoPortClient.ProgrammePageUrl).
    sourceUrls("KinoPort") shouldBe "https://gcsw.pl/"
  }

  it should "link a Cinema City venue to its public venue page by externalCode" in {
    // Poznań Plaza is `cinemaCity("1078", …)`; the id is load-bearing in the URL.
    sourceUrls("Cinema City Poznań Plaza") shouldBe "https://www.cinema-city.pl/kina/cinema-city/1078"
  }

  it should "link a Helios venue to its own repertoire page" in {
    sourceUrls("Helios Posnania") shouldBe "https://helios.pl/poznan/kino-helios"
  }

  it should "link a bespoke own-site venue to its own site URL constant" in {
    // KinoPodBaranamiClient fetches from its `BaseUrl`.
    sourceUrls("Kino Pod Baranami") shouldBe "https://kinopodbaranami.pl"
  }

  it should "link a Bilety24-platform venue to its bilety24 base URL" in {
    // Kino Luna is wired `bilety24Subdomain(KinoLuna)` (a `Bilety24Client` on its own bilety24.pl subdomain),
    // and the client surfaces that base URL as its public page.
    sourceUrls("Kino Luna") shouldBe "https://kinoluna.bilety24.pl"
  }

  it should "reach RCK Kołobrzeg over plain HTTP, whose TLS certificate expired 2026-07-18" in {
    // Kino Wybrzeże's `*.rck.kolobrzeg.pl` leaf expired on 2026-07-18 and RCK has
    // not renewed it, so every HTTPS handshake fails validation and the venue went
    // dark. The portal serves the identical page over plain HTTP (no redirect), so
    // the catalog fetches it there — same as the other own-site venues that never
    // offered working TLS (Kino Moskwa, Kino Sokół, Kino Bułgarska). Pinned here
    // because the scheme is the whole fix: flip it back to https and the scrape
    // silently returns to red on /uptime.
    sourceUrls("Wybrzeże") shouldBe "http://bilety.rck.kolobrzeg.pl"
  }

  it should "reach Kozienicki Dom Kultury over plain HTTP, whose TLS certificate expired 2026-08-07" in {
    // Same shape as Kołobrzeg above, one year later: the `*.dkkozienice.pl`
    // wildcard leaf (nazwaSSL DV TLS G2 E29 CA) expired on 2026-08-07 and the
    // venue went red the same night, while it was screening four films a day.
    // The MSI portal answers the identical month page over plain HTTP with no
    // redirect to HTTPS — byte-for-byte identical to the `https -k` fetch — so
    // the catalog reads it there. Pinned because the scheme IS the fix: flip it
    // back to https and the scrape returns to red on /uptime.
    sourceUrls("Kozienicki Dom Kultury") shouldBe "http://bilety.dkkozienice.pl"
  }

  it should "reach Nowe Kino Warszawa over plain HTTP, whose TLS certificate expired 2026-09-08" in {
    // Same shape again, one month later: the `*.mck-gostynin.pl` wildcard leaf
    // (Certum Domain Validation CA SHA2) expired on 2026-09-08 and the venue went
    // red on /uptime the same night. The MSI portal answers the identical month
    // page over plain HTTP with no redirect to HTTPS — byte-for-byte identical to
    // the `https -k` fetch — so the catalog reads it there. Pinned because the
    // scheme IS the fix: flip it back to https and the scrape returns to red.
    sourceUrls("Nowe Kino Warszawa") shouldBe "http://bilety.mck-gostynin.pl"
  }

  it should "reach Kino Grażyna over plain HTTP, whose TLS certificate expired 2026-12-01" in {
    // The same shape once more: the venue's Let's Encrypt leaf (YE2) for
    // bilety.kinostrzelin.pl was not renewed and expired on 2026-12-01 08:38 UTC; the
    // venue went onto the Filmweb fallback 13 minutes later. Plain HTTP serves the
    // MSI month page (12 December titles) with no redirect, so the catalog reads it
    // there. Pinned because the scheme IS the fix.
    sourceUrls("Kino Grażyna") shouldBe "http://bilety.kinostrzelin.pl"
  }

  it should "reach Kino Wolność (Szczecinek) over plain HTTP, whose TLS certificate expired 2026-12-11" in {
    // And again: bilety.sapik.pl's Certum OV leaf expired on 2026-12-11 15:31 UTC, and
    // the venue went onto the Filmweb fallback that evening. Plain HTTP serves the MSI
    // month page (2026-12-12: identical to the `https -k` fetch); only the bare root
    // 302s to https, and the client never asks for it. Pinned because the scheme IS the fix.
    sourceUrls("Kino Wolność") shouldBe "http://bilety.sapik.pl"
  }

  it should "reach Kino Kijów over plain HTTP, whose TLS certificate expired 2026-12-14" in {
    // The `*.kijow.pl` Certum DV leaf expired on 2026-12-14 09:33 UTC. Filmweb does not cover the
    // venue, so it went dark. Plain HTTP serves the MSI month page (2026-12-15: 173 December
    // screenings) with no redirect. Pinned because the scheme IS the fix.
    sourceUrls("Kino Kijów") shouldBe "http://kupbilet.kijow.pl"
  }

  it should "omit a venue whose scraper has no stable public page (Multikino is slug-only)" in {
    // MultikinoClient stores only the 4-digit id, which maps to no public URL.
    sourceUrls.get("Multikino Stary Browar") shouldBe None
  }

  it should "only ever produce absolute http(s) URLs" in {
    sourceUrls.values.foreach(u => withClue(s"$u: ")(u should startWith regex "https?://".r))
  }

  private val servingState = services.fallback.FallbackState("Kino", active = true, "Filmweb", None, None, None, None, 0, None, None,
    java.time.Instant.EPOCH, Nil)

  "tagsFor" should "layer the FtFW tag on top of the client marker while in fallback" in {
    CinemaClientMarkers.tagsFor(Some("shared:FilmwebShowtimesClient"), None, Some(servingState)) shouldBe
      Set("shared:FilmwebShowtimesClient", "fallback:FtFW")
  }

  it should "carry the source page as a url: tag alongside the client marker" in {
    CinemaClientMarkers.tagsFor(Some("custom:RialtoClient"), Some("https://www.kinorialto.poznan.pl"), None) shouldBe
      Set("custom:RialtoClient", "url:https://www.kinorialto.poznan.pl")
  }

  it should "drop the FtFW tag once the cinema is no longer in fallback" in {
    CinemaClientMarkers.tagsFor(Some("custom:RialtoClient"), None, None) shouldBe
      Set("custom:RialtoClient")
  }

  it should "yield the bare FtFW tag when there is no client marker or url" in {
    CinemaClientMarkers.tagsFor(None, None, Some(servingState)) shouldBe Set("fallback:FtFW")
  }
}
