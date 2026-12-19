import SwiftUI
import UIKit
import StoreKit

@main
struct KinowoApp: App {
    @State private var store: RepertoireStore
    @State private var details: DetailsStore
    @State private var catalog: CatalogStore
    @State private var prefs: UserPreferences
    @State private var authService: AuthService
    @State private var sync: StateSyncService
    @State private var deepLink = DeepLinkCoordinator()
    @State private var clientSupport: ClientSupportStore
    /// The one location resolver: the city gate, the picker's "use my
    /// location" button and `ContentView`'s "switch city?" check share it.
    /// A `@StateObject`, so it (and its `CLLocationManager`) is built once.
    @StateObject private var locationResolver: LocationCityResolver
    /// The one poster disk cache: the grid and detail images read it through
    /// the environment, `store` purges it daily.
    private let posters: PosterStore
    /// The composition root reads the platform's clock and launch environment once, here, and hands
    /// them down: the stores take them as parameters, the views through the environment.
    private let clock: any Clock
    private let launch: LaunchEnvironment

    init() {
        let clock = SystemClock()
        let launch = LaunchEnvironment.read()
        self.clock = clock
        self.launch = launch

        // Force the resolved language at process start so the bundle's
        // preferred localization (what `Text`/`String(localized:)` resolve
        // against) matches the choice from the first frame. StoreKit's
        // storefront lookup is async and can't block this synchronous
        // initializer, so the first resolution only sees an explicit pick or
        // the device-preferred language (falling back to English) —
        // `resolveStorefrontLanguage()` below re-resolves with the storefront
        // once it's available and primes `AppleLanguages` for the *next*
        // launch. iOS reads `AppleLanguages` only at launch, so an in-session
        // language switch persists the new tag here too and fully lands on
        // relaunch; the root `.environment(\.locale)` below flips SwiftUI
        // `Text` in-session.
        let preferences = UserPreferences(launch: launch)
        preferences.primeNextLaunchLanguage(storefrontCountry: nil)
        let authService = AuthService.live()
        let posters = PosterStore()
        self.posters = posters
        _store = State(initialValue: RepertoireStore(
            cache: .repertoire(in: ConditionalPayloadCache<Film>.defaultDirectory), posters: posters,
            clock: clock, launch: launch))
        _details = State(initialValue: DetailsStore(
            cache: .details(in: ConditionalPayloadCache<FilmDetails>.defaultDirectory), clock: clock))
        _catalog = State(initialValue: CatalogStore(launch: launch))
        _clientSupport = State(initialValue: ClientSupportStore(appVersion: launch.appVersion))
        _locationResolver = StateObject(wrappedValue: LocationCityResolver(clock: clock))
        _prefs = State(initialValue: preferences)
        _authService = State(initialValue: authService)
        _sync = State(initialValue: StateSyncService(prefs: preferences, signedInUser: { authService.user }))
        #if DEBUG
        Self.seedUITestPoster(into: posters, launch: launch)
        #endif
    }

    /// Re-resolve the language once the real App Store storefront is known,
    /// and prime `AppleLanguages` for the *next* launch — this can't change
    /// the current session's bundle (iOS only reads `AppleLanguages` at
    /// process start), only make the following launch storefront-aware.
    /// Skipped if the user has since made an explicit pick, which always wins.
    private func resolveStorefrontLanguage() async {
        let storefrontCountry = await Storefront.current?.countryCode
        guard LanguageSelection.explicit() == nil else { return }
        prefs.primeNextLaunchLanguage(storefrontCountry: storefrontCountry)
    }

    #if DEBUG
    /// `KINOWO_UITEST_SEED_POSTER=1`: put one poster in `PosterStore` before
    /// the first frame, under a URL nothing can download
    /// (`RepertoireStore.uiTestSeededPosterURL`). Every screen that reads the
    /// cache renders it; any screen that re-downloads instead shows "Brak
    /// plakatu" — which is how `DetailPosterCacheUITests` tells the two apart
    /// without a network.
    private static func seedUITestPoster(into posters: PosterStore, launch: LaunchEnvironment) {
        guard RepertoireStore.uiTestPosterSeedEnabled(in: launch) else { return }
        let size = CGSize(width: 60, height: 90)
        let image = UIGraphicsImageRenderer(size: size).image { context in
            UIColor.systemTeal.setFill()
            context.fill(CGRect(origin: .zero, size: size))
        }
        guard let data = image.pngData() else { return }
        posters.seed(data, for: RepertoireStore.uiTestSeededPosterURL)
    }
    #endif

    var body: some Scene {
        WindowGroup {
            withLaunchTasks(configuredRoot).detectingFoldable()
        }
    }

    /// The root with every store in the environment, then the language and theme.
    private var configuredRoot: some View {
        gatedRoot
            .environment(store)
            .environment(details)
            .environment(catalog)
            .environment(prefs)
            .environment(authService)
            .environment(\.stateSync, sync)
            .environment(deepLink)
            .environmentObject(locationResolver)
            .environment(\.posterStore, posters)
            .environment(\.clock, clock)
            .environment(\.launch, launch)
            // Follow the selected (country-independent) language for
            // in-session SwiftUI `Text(LocalizedStringKey)` resolution
            // (keyed to the choice so a switch re-localizes the view tree).
            //
            // Language ONLY, deliberately NOT country too: `/api/catalog`
            // (`CatalogController.catalog()`, web) is served identically by
            // every deployment — no per-country branching at all — so a
            // country switch has nothing catalog-side that needs a rebuild
            // to pick up. Repertoire data is re-pointed directly instead,
            // by whoever actually changes country, through `switchCountry`
            // (`handleDeepLink`, `CityChoiceView`), and
            // `CityGate`'s own `ContentView().task(id: slug)` re-fires off
            // the CITY slug the moment one is chosen for the new country —
            // neither needs this tree torn down. Keying on country too
            // (tried, reverted) instead tore down `CityGate`'s own in-progress
            // country→city picker flow (`CityChoiceView`) the instant a
            // country was tapped, since the remount reset the whole subtree's
            // local `@State` before the user could pick a city for it.
            .environment(\.locale, Locale(identifier: prefs.selectedLanguage))
            .id(prefs.selectedLanguage)
            .preferredColorScheme(.dark)
            .tint(Color(red: 0.42, green: 0.67, blue: 0.87))
    }

    /// The launch-time tasks and the deep-link entry points.
    private func withLaunchTasks(_ view: some View) -> some View {
        view
            .task { await authService.checkSession() }
            // Minimum-supported-version gate, asked of the same deployment
            // as `/api/catalog`. Fails open: only a definite "below the
            // minimum" answer swaps the app for `UpdateRequiredView`.
            .task { await clientSupport.check(baseURL: kinowoBaseURL) }
            .task { await resolveStorefrontLanguage() }
            // A kinowo.net Universal Link (or kinowo:// link) opened the
            // app. Switch the city eagerly so the CityGate flips straight to
            // it on a cold launch; ContentView applies the filters + film.
            .onOpenURL { handleDeepLink($0) }
            #if DEBUG
            // UI tests can't deliver a real Universal Link, so they inject
            // one through the same path via a launch-env var (mirrors the
            // KINOWO_UITEST_FIXTURE / KINOWO_FORCE_DETECTED_CITY hooks).
            .task {
                if let raw = launch.value("KINOWO_UITEST_DEEPLINK"),
                   let url = URL(string: raw) {
                    handleDeepLink(url)
                }
            }
            #endif
    }

    /// Route an inbound deep link: switch the city eagerly (so a cold launch
    /// from a link lands on the linked city's CityGate result) and park the
    /// parsed link for `ContentView` to apply its filters + film push.
    private func handleDeepLink(_ url: URL) {
        guard let link = catalog.deepLink(from: url) else { return }
        // A link on another country's deployment (showtimes-uk / showtimes-de)
        // must switch the country too, or the city would resolve against the
        // wrong deployment's catalog — and the stores must be re-pointed at
        // that deployment too (`switchCountry`), or `use(citySlug:)` fetches
        // the new country's city from the old one. The UI language is
        // unaffected — it's a fully independent preference (see
        // `LanguageSelection`), so a cross-country link never changes it.
        link.moves(selectedCountry: prefs.selectedCountry.code, selectedCity: prefs.selectedCity).forEach(apply)
        deepLink.pending = link
    }

    private func apply(_ move: DeepLink.Move) {
        switch move {
        case .country(let code): switchCountry(to: catalog.country(code: code), prefs: prefs, store: store, details: details)
        case .city(let slug): switchCity(to: slug)
        }
    }

    /// Chooses `slug` and points both stores at it, in the zone the catalog gives it for the country now selected.
    private func switchCity(to slug: String) {
        prefs.setCity(slug)
        store.use(citySlug: slug, timeZone: catalog.zone(ofSlug: slug, inCountry: prefs.selectedCountry))
        details.use(citySlug: slug)
    }

    /// `root`, unless the server says this build is no longer supported —
    /// then a full-screen block whose only way out is the App Store.
    @ViewBuilder
    private var gatedRoot: some View {
        if let storeURL = clientSupport.requiredUpdate {
            UpdateRequiredView(storeURL: storeURL)
        } else {
            root
        }
    }

    /// Normally `ContentView`. In DEBUG, setting the `KINOWO_TUNING` launch
    /// env var swaps in the non-prod `ShowtimeTuningScreen` instead — a quick
    /// way to dial in the showtime-pill look on a real device without adding
    /// any UI to the shipping app.
    @ViewBuilder
    private var root: some View {
        #if DEBUG
        if launch.isSet("KINOWO_TUNING") {
            ShowtimeTuningScreen(clock: clock)
        } else {
            CityGate()
        }
        #else
        CityGate()
        #endif
    }
}
