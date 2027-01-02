import Foundation
import Observation
// The Xcode app compiles this file into one flat module alongside every
// Model/Auth file, where no module named `KinowoCore`/`KinowoAuth` exists —
// `canImport` is false there, so this compiles to nothing and every symbol
// below resolves exactly as it does today. Only the standalone `KinowoNetworking`
// SPM target (see `Package.swift`) sees these as true, which is what lets
// `swift test` drive `RepertoireStore` directly instead of only through the
// decoder line `LocalServerRepertoireTests` exercises.
#if canImport(KinowoCore)
@testable import KinowoCore
#endif
#if canImport(KinowoAuth)
@testable import KinowoAuth
#endif

@MainActor
@Observable
final class RepertoireStore {
    var films: [Film] = []
    var isLoading: Bool = false
    var error: Error? = nil
    /// The city whose repertoire `films` currently holds, or nil before the
    /// first successful load OR while a switch (`use(citySlug:)`/`use(country:)`,
    /// via `resetForCitySwitch`) has dropped it. A deep link's film lookup
    /// waits for this to equal its target slug — nil is just another shade of
    /// "not yet" alongside the wrong slug, so clearing it mid-switch is safe.
    private(set) var loadedCitySlug: String?
    /// The current city's cinema universe + area grouping (`/api/cinemas`).
    /// `.empty` (flat) until fetched; a split city (London) drives the
    /// multi-select area picker off `catalog.areas`, a flat city ignores it and
    /// keeps the single-select pill bar.
    private(set) var catalog: CinemaCatalog = .empty

    private let endpoint: ConditionalListEndpoint<Film>
    private var base: URL { endpoint.base }
    private var citySlug: String { endpoint.citySlug }
    /// The zone the on-foreground re-prune drops past showtimes on — the CITY's
    /// wall-clock (London on Europe/London, not Warsaw). Set from the country in
    /// `use(country:)`, which is the fallback, and overridden per city by
    /// `use(citySlug:timeZone:)`: a country has one zone to offer and the US
    /// needs six, so pruning a Knoxville showtime on the country's would drop it
    /// three hours early. Defaults to Warsaw for the Poland-default init.
    private var timeZone: TimeZone = .warsaw
    private let session: URLSession
    /// Asked for `now` only where the store acts on its own (a city switch kicking a reload, a zone
    /// adopted); the callers' `reload(now:)` etc. pass the time they already read.
    private let clock: any Clock
    /// The launch hooks (`KINOWO_UITEST_*`), read once at launch by the composition root.
    private let launch: LaunchEnvironment
    /// The app's one poster disk cache, purged daily by `reconcilePostersIfNeeded`.
    private let posters: PosterStore
    /// The city `catalog` was fetched for, so a static catalog isn't re-fetched
    /// on every stale-repertoire reload — only on an actual city/country switch.
    private var catalogCitySlug: String?

    /// `base` is the bare host (`https://kinowo.net`); the fetch URL is
    /// `…/{citySlug}/api/repertoire`. `address.citySlug` defaults to the fallback
    /// city so the existing default-init call sites (UI-test fixture, tuning
    /// screen) keep working; the app points it at the resolved city via
    /// `use(citySlug:)` once the first-launch gate lands. `posters` is the
    /// composition root's `PosterStore`, the one the grid's images read.
    init(at address: ListingAddress = ListingAddress(), session: URLSession = .shared,
         cache: ConditionalPayloadCache<Film>, posters: PosterStore,
         clock: any Clock, launch: LaunchEnvironment = .empty) {
        self.clock = clock
        self.launch = launch
        endpoint = ConditionalListEndpoint(
            base: address.base, citySlug: address.citySlug, endpoint: "repertoire", cache: cache, session: session)
        self.session = session
        self.posters = posters
    }

    /// Re-point at a different country's deployment: rebuild the base + URL,
    /// drop the freshness stamp, and reload so the grid swaps to the new
    /// country's repertoire. The city slug is preserved; when it isn't served by
    /// the new deployment the fetch simply comes back empty until the user picks
    /// a city the new country serves.
    func use(country: Country) {
        // Always adopt the country's zone (even if the URL is unchanged) so the
        // re-prune reasons in the right wall-clock.
        adopt(zone: country.timeZone)
        guard endpoint.repoint(base: country.baseURL) else { return }
        // The new deployment has its own cinema roster/areas — drop the stale one.
        catalog = .empty
        catalogCitySlug = nil
        resetForCitySwitch()
        Task { await reload(now: clock.now()) }
    }

    /// Re-point at a different city: rebuild the URL, drop the freshness
    /// stamp (both in `ConditionalListEndpoint.repoint`) so the next `reload`/`reloadIfStale` actually fetches, and
    /// kick a reload so the grid swaps to the new city's repertoire.
    /// `timeZone` is the new city's own (`[City].zone(ofSlug:fallback:)`), which
    /// callers resolve against the catalog. It is adopted even when the URL is
    /// unchanged — re-selecting the same slug on a different country lands here —
    /// so the re-prune always reasons in the city actually being shown.
    func use(citySlug: String, timeZone: TimeZone) {
        adopt(zone: timeZone)
        use(citySlug: citySlug)
    }

    /// `use(citySlug:timeZone:)` for a caller with no zone to offer: the one in force stays.
    func use(citySlug: String) {
        guard endpoint.repoint(citySlug: citySlug) else { return }
        // A new city has its own cinemas/areas — clear so the split panel doesn't
        // briefly show the previous city's areas mid-switch.
        catalog = .empty
        catalogCitySlug = nil
        resetForCitySwitch()
        Task { await reload(now: clock.now()) }
    }

    /// Reason in `zone` from now on. The UI-test fixture is dated in the store's
    /// zone, so it is served again in the new one: the grid judges "today" in
    /// the city's zone, and a fixture dated in the old one is a day off for part
    /// of every day (a UK launch at 23:00-24:00 London dated it on Warsaw's
    /// tomorrow, and "Today" read "No showtimes.": Order independence #102).
    private func adopt(zone: TimeZone) {
        timeZone = zone
        if uiTestFixtureEnabled {
            films = RepertoireStore.uiTestFixture(now: clock.now(), zone: zone, launch: launch)
        }
    }

    /// Drop the OUTGOING city/deployment's repertoire so `content`'s
    /// `isLoading && films.isEmpty` branch shows the loading state instead of
    /// the previous city's films while the new one's fetch is in flight — a
    /// switch used to leave `films` populated across it (documented on
    /// `loadedCitySlug` below as "no empty flash"), which read as the WRONG
    /// city's grid hanging around for a beat rather than as a clean load.
    /// Immediately re-checks the disk cache for the new city right after, so a
    /// warm cache still shows instantly instead of a spinner; only a
    /// genuinely cold one waits on the network `reload()` the caller kicks off
    /// next.
    private func resetForCitySwitch() {
        films = []
        loadedCitySlug = nil
        loadCachedData(now: clock.now())
    }

    func loadCachedData(now: Date) {
        // Warm-start UI-test hook: deliver the fixture synchronously so the grid
        // mounts at first paint, exactly like a warm disk cache.
        if uiTestFixtureEnabled {
            films = RepertoireStore.uiTestFixture(now: now, zone: timeZone, launch: launch)
            return
        }
        // A warm start fills an empty listing from the disk cache, never replaces one already showing.
        if films.isEmpty, let cached = endpoint.cachedBody() { films = cached }
    }

    func reload(now: Date) async {
        // UI tests run against the in-memory fixture, never the network.
        if uiTestFixtureEnabled { return reloadFromFixture(now: now) }
        await reloadFromNetwork(now: now)
    }

    private func reloadFromFixture(now: Date) {
        error = nil
        endpoint.markReloaded(now: now)
        loadedCitySlug = citySlug
    }

    private func reloadFromNetwork(now: Date) async {
        // A city/country switch mid-fetch re-points the endpoint and kicks its
        // own reload; this one's late response comes back `.superseded` and
        // must neither touch `films` nor clear the NEW request's spinner.
        let requestURL = endpoint.url
        isLoading = true
        error = nil
        defer { if endpoint.url == requestURL { isLoading = false } }
        // The cinema catalog (universe + areas) is static per city; fetch it once
        // per city alongside the repertoire, independent of the listing's success.
        await fetchCatalogIfNeeded()
        let outcome = await Attempt.of { try await endpoint.fetch(now: now, callerIsEmpty: { films.isEmpty }) }
        switch outcome {
        case .success(let fetched): adopt(fetched.adoption, now: now)
        case .failure(let failure): error = failure
        }
    }

    /// Takes what a fetch came back with. A reply is re-pruned locally rather than trusted: a foreground
    /// reload runs `pruneStaleShowings()` first (see ContentView's scenePhase handler), and a response
    /// generated even a little earlier than it's applied here — or a 304's cached entry, the RAW payload
    /// from whenever it was last fetched — would otherwise silently undo that prune with screenings that
    /// have since crossed the 30-minute cutoff.
    private func adopt(_ adoption: ConditionalFetchOutcome<Film>.Adoption, now: Date) {
        switch adoption {
        case .dropped:
            break
        case .standing:
            // 304 says the CACHED body is current, which is the same thing as "`films` is current" only
            // if the cache was actually read into it — on a cold launch the disk read can happen before
            // the deep link re-points the store, for the wrong city. `.replaced` carries the entry then.
            loadedCitySlug = citySlug
        case .replaced(let rows):
            films = rows.prunedPastShowings(now: now, zone: timeZone)
            loadedCitySlug = citySlug
        }
    }

    /// Fetch `/api/cinemas` once per city. Best-effort: on any failure the prior
    /// `catalog` (or `.empty` = flat) stands, so the flat pill-bar path still
    /// works even if this call fails.
    private func fetchCatalogIfNeeded() async {
        guard catalogCitySlug != citySlug else { return }
        let city = citySlug
        let sent = CinemaCatalog.url(base: base, slug: city)
        let attempt = await Attempt.send(CinemaCatalog.request(url: sent), over: session)
        // Same late-landing guard as `reload`: the switch already cleared `catalog` for the new city,
        // don't refill it with the old one's.
        let current = CinemaCatalog.url(base: base, slug: citySlug)
        let reply = AppLog.attempt("/api/cinemas") { try CinemaCatalog.reply(attempt, sentURL: sent, currentURL: current) }
        guard let fetched = reply ?? nil else { return }
        catalog = fetched
        catalogCitySlug = city
    }

    func reloadIfStale(now: Date) async {
        guard endpoint.isStale(now: now) else { return }
        await reload(now: now)
    }

    func pruneStaleShowings(now: Date) {
        let pruned = films.prunedPastShowings(now: now, zone: timeZone)
        if pruned != films { films = pruned }
    }

    /// Once a day, after the repertoire has loaded, drop cached posters for
    /// films that no longer have any future screening. `films` is already
    /// pruned (server-side and by `prunedPastShowings`) to films with a
    /// future showing, so its poster + fallback URLs are exactly the set
    /// worth keeping; `PosterStore.reconcile` deletes every other cached
    /// poster. Guarded on a non-empty list so a failed cold load (no
    /// network, no disk cache) can't wipe the whole poster cache.
    /// `lastPurgeDay` is the day the previous purge ran (`UserPreferences.posterPurgeDay`);
    /// returns the day to record when this call purged, nil when it did nothing.
    func reconcilePostersIfNeeded(now: Date, lastPurgeDay: String?) async -> String? {
        let today = DateFilter.iso(now, zone: timeZone)
        guard let keepURLs = PosterPurge.keepURLs(films: films, lastPurgeDay: lastPurgeDay, today: today) else { return nil }
        await posters.reconcile(keepURLs: keepURLs)
        return today
    }
}

// MARK: - UI-test fixture hook

// Every `KINOWO_UITEST_*` hook below is compiled into DEBUG builds only, like
// `Country.uiTestServer`: a release build has no way to swap its listing for a
// fixture, whatever its launch environment says — the hooks' names are not even
// in its binary. The release half (the `#else` at the end) is the two members the
// production path reads, fixed off.
#if DEBUG
extension RepertoireStore {
    /// When `KINOWO_UITEST_FIXTURE=1` (DEBUG builds only), the store serves a
    /// deterministic in-memory repertoire instead of the network — the grid
    /// mounts at first paint like a warm cache, independent of real network
    /// timing (the live repertoire is empty late at night). `false` in every
    /// normal run, so the production code path is untouched.
    var uiTestFixtureEnabled: Bool { launch.isOn("KINOWO_UITEST_FIXTURE") }

    /// A poster URL that can only ever resolve from `PosterStore`'s on-disk
    /// cache: `.invalid` is the reserved TLD that never resolves, so any
    /// screen that re-downloads instead of reading the cache shows "Brak
    /// plakatu". `KINOWO_UITEST_SEED_POSTER=1` primes the cache for it (see
    /// `seedUITestPoster`) and hands it to the fixture films.
    static let uiTestSeededPosterURL = URL(literal: "https://poster.invalid/fixture-poster.png")

    /// Off by default: giving every fixture card a poster changes the grid's
    /// layout, which the spacing/inset suites measure. Only the poster-cache
    /// suite turns it on.
    static func uiTestPosterSeedEnabled(in launch: LaunchEnvironment) -> Bool { launch.isOn("KINOWO_UITEST_SEED_POSTER") }

    /// Deterministic stand-in repertoire served when the fixture hook is on —
    /// enough cards to fill the grid well past the first row so the top
    /// content inset actually matters. No poster URLs unless
    /// `KINOWO_UITEST_SEED_POSTER=1`: the cards lay out from their fixed
    /// aspect ratio, keeping the test fully offline.
    ///
    /// Its days are `now`'s calendar days in `zone`, the zone the store (and the
    /// grid's "today") reasons in, never Warsaw's: see `adopt(zone:)`.
    static func uiTestFixture(now: Date, zone: TimeZone, launch: LaunchEnvironment) -> [Film] {
        let poster = uiTestPosterSeedEnabled(in: launch) ? uiTestSeededPosterURL : nil
        return (1...12).map { n in
            Film(
                title: "Film \(n)",
                posterURL: poster,
                fallbackPosterURLs: [],
                runtimeMinutes: 120,
                releaseYear: 2026,
                genres: ["Dramat"],
                // A certificate so the age-rating badge is exercised on the
                // grid (CardsVisibleUITests). Absence is covered by the
                // AgeRatingDecodeTests unit path.
                ageRating: "15",
                ratings: uiTestRatings(launch),
                countries: ["Polska"],
                // Non-empty so the detail screen's director / cast meta blocks
                // actually render — `metaBlock` omits a block whose value is
                // empty, and LocalizationUITests asserts on their captions.
                directors: ["Jan Kowalski"],
                cast: ["Anna Nowak", "Piotr Wiśniewski"],
                // Today AND tomorrow, so the carousel's neighbour day is
                // populated too: a swipe can commit to a day that actually has
                // cards, so the "did the next day's cards land on screen" path is
                // exercised (DaySwipeCardsVisibleUITests). A today-only fixture
                // left every neighbour empty.
                showings: [
                    fixtureDay(offsetDays: 0, label: "Dziś", now: now, zone: zone, launch: launch),
                    fixtureDay(offsetDays: 1, label: "Jutro", now: now, zone: zone, launch: launch)
                ]
            )
        }
    }

    /// No ratings, so every card is the same height for the layout suites.
    /// `KINOWO_UITEST_PENDING_RATINGS=1` gives each card the links of a new release
    /// whose scores are not in yet: an IMDb page and a Filmweb page, no scores
    /// (RatingLessPillsUITests).
    private static func uiTestRatings(_ launch: LaunchEnvironment) -> Film.Ratings {
        guard launch.isOn("KINOWO_UITEST_PENDING_RATINGS") else { return .empty }
        return Film.Ratings(
            imdb: nil, imdbURL: URL(string: "https://www.imdb.com/title/tt7654321/"),
            metascore: nil, metacriticURL: nil,
            rottenTomatoes: nil, rottenTomatoesURL: nil,
            filmweb: nil, filmwebURL: URL(string: "https://www.filmweb.pl/film/Fixture-2026-1"),
            filmwebRatingPending: true)
    }

    /// The `KINOWO_UITEST_ROOM_SHOWTIMES` slots as (time, room): late enough to
    /// survive `pruneStaleShowings`. The short rooms' bubbles fit the card, so
    /// only the left-edge pills' bubbles have to be shifted; the last room is
    /// wider on one line than any phone's card, so its bubble has to wrap.
    private static let uiTestRoomShowtimes: [(time: String, room: String)] = [
        ("23:56", "Sala 1"),
        ("23:57", "Sala 2"),
        ("23:58", "Sala 3"),
        ("23:59", "Sala 4 – Dolby Atmos IMAX Laser"),
    ]

    /// The `KINOWO_UITEST_TAGGED_SHOWTIMES` slots as (time, format): a mix that
    /// varies in dimension AND version, so the detail screen offers both rows
    /// of tag pills (FilmTagPillsUITests). Late, to survive `pruneStaleShowings`.
    private static let uiTestTaggedShowtimes: [(time: String, format: String)] = [
        ("23:55", "2D NAP"),
        ("23:56", "2D DUB"),
        ("23:57", "3D DUB"),
        ("23:58", "3D NAP"),
    ]

    /// One fixture day, `offsetDays` calendar days after `now`'s in `zone`,
    /// carrying a single late slot so it survives `pruneStaleShowings`.
    private static func fixtureDay(offsetDays: Int, label: String, now: Date, zone: TimeZone,
                                  launch: LaunchEnvironment) -> DayShowings {
        var calendar = Calendar(identifier: .gregorian)
        calendar.timeZone = zone
        let day = calendar.date(byAdding: .day, value: offsetDays, to: now) ?? now
        return DayShowings(
            date: DateFilter.iso(day, zone: zone),
            label: label,
            cinemas: fixtureCinemas(launch)
        )
    }

    /// The fixture day's cinemas. Normally one URL-less cinema, which keeps
    /// every card the same height for the layout suites.
    ///
    /// `KINOWO_UITEST_SHARED_CINEMA_URL=1` swaps in the shape a real listing
    /// has and this one didn't: two venues of one chain behind a SINGLE
    /// per-film URL, plus a cinema with a URL of its own.
    /// CinemaLinkRowUITests drives the detail screen's link row with it.
    ///
    /// `KINOWO_UITEST_ROOM_SHOWTIMES=1` gives that cinema a row of format-less
    /// slots, each with its own room, so the pills span the card edge to edge
    /// and each room tooltip is told apart by its text (RoomTooltipUITests).
    ///
    /// `KINOWO_UITEST_TAGGED_SHOWTIMES=1` gives it 2D/3D x NAP/DUB slots for the
    /// detail screen's tag pills (FilmTagPillsUITests).
    private static func fixtureCinemas(_ launch: LaunchEnvironment) -> [CinemaShowings] {
        if launch.isOn("KINOWO_UITEST_ROOM_SHOWTIMES") {
            let slots = uiTestRoomShowtimes.map { time, room in
                Showtime(time: time, format: "", room: room, bookingURL: nil)
            }
            return [CinemaShowings(cinema: "Kino", cinemaURL: nil, showtimes: slots)]
        }
        if launch.isOn("KINOWO_UITEST_TAGGED_SHOWTIMES") {
            let slots = uiTestTaggedShowtimes.map { time, format in
                Showtime(time: time, format: format, room: nil, bookingURL: nil)
            }
            return [CinemaShowings(cinema: "Kino", cinemaURL: nil, showtimes: slots)]
        }
        let slot = [Showtime(time: "23:59", format: "2D", room: nil, bookingURL: nil)]
        guard launch.isOn("KINOWO_UITEST_SHARED_CINEMA_URL") else {
            return [CinemaShowings(cinema: "Kino", cinemaURL: nil, showtimes: slot)]
        }
        let chain = URL(string: "https://www.multikino.example/filmy/fixture")
        return [
            CinemaShowings(cinema: "Multikino Alfa", cinemaURL: chain, showtimes: slot),
            CinemaShowings(cinema: "Multikino Beta", cinemaURL: chain, showtimes: slot),
            CinemaShowings(cinema: "Kino Solo",
                           cinemaURL: URL(string: "https://kinosolo.example/film"),
                           showtimes: slot),
        ]
    }
}
#else
extension RepertoireStore {
    /// Release builds read no UI-test hook: the network always serves the listing.
    var uiTestFixtureEnabled: Bool { false }
    static func uiTestFixture(now: Date, zone: TimeZone, launch: LaunchEnvironment) -> [Film] { [] }
}
#endif
