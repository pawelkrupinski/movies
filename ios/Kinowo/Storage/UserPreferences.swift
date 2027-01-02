import Foundation
import Observation
// See `RepertoireClient.swift`: a no-op in the Xcode app's flat module, true only in the
// `KinowoAuth` SPM target, where `LaunchEnvironment` lives in `KinowoCore`.
#if canImport(KinowoCore)
@testable import KinowoCore
#endif

/// Hears the local edits the signed-in account must learn about, synchronously
/// inside the call that made them — so while it runs, `selectedCountry` is
/// still the country the edit was made in, and a pick is pending before any
/// reconcile that follows it can read the account's older value.
/// `StateSyncService`, while signed in.
@MainActor
protocol PreferencesEditListener: AnyObject {
    /// Once per hide/unhide/clear-all — the SPECIFIC operation, not just "the
    /// set changed" — so the listener can call the matching granular endpoint
    /// instead of inferring one from a before/after diff.
    func hiddenFilmsEdited(_ change: HiddenFilmsChange)
    /// Every `setLanguage` that changed the language: an explicit pick, or the
    /// listener itself adopting the account's.
    func languageChanged(to language: String)
}

/// UserDefaults-backed per-device preferences: hidden films and the
/// cross-platform `disabledCinemas` exclusion set.
/// Mirrors what the web app stores in `localStorage` for anonymous users.
///
/// `@Observable`, so a view re-renders only when a property its body read
/// changes — a swipe-hint stamp no longer redraws every film card.
@MainActor
@Observable
final class UserPreferences {
    /// The hidden titles of the country being browsed. Stored PER COUNTRY
    /// (one `hiddenFilms_<code>` key each), like the server's
    /// `/api/me/{country}/hidden-films` buckets and Android's store, so a
    /// country switch shows that country's own set instead of carrying the
    /// previous one across. Re-read from the store by `setCountry`.
    private(set) var hiddenFilms: Set<String> = []
    /// The excluded-cinemas set, shared in NAME only with the web's
    /// `disabledCinemas` localStorage key — both are device-local, neither
    /// round-trips through `StateSyncService` any more (only hiddenFilms
    /// does). It is THE cinema filter: the Filtry sheet's "Kina" section
    /// adds/removes names here — one checkbox per cinema on a flat city, area
    /// groups on a split one — and `filteredFor` drops them. Global across
    /// cities like the web, so a stale name from another city never matches
    /// (which is why a city switch needs no reset).
    private(set) var disabledCinemas: Set<String> = []
    /// True once the user has swiped between Filmy / Kina at least once.
    private(set) var hasSwipedScreens: Bool = false
    /// `yyyy-MM-dd` of the last day the swipe hint was shown, or "" if never.
    private(set) var swipeHintShownDate: String = ""
    /// Slug of the city the user is browsing, or `nil` until the
    /// first-launch gate resolves one (by location or explicit pick).
    private(set) var selectedCity: String?
    /// The most-recent `chosen→nearest` pair the "switch city?" prompt was
    /// shown for, or `nil` if never. Only the single latest pair is kept, so
    /// returning to a previously-declined city re-arms the prompt.
    private(set) var citySwitchPromptKey: String?
    /// Countries `StateSyncService` has done the one-time local→server
    /// hiddenFilms migration for (see `HiddenFilmsClient`). Per-country, not
    /// one global flag — hiddenFilms is per-country now, and a device might
    /// migrate PL today and not touch the US bucket for months. After a
    /// country is in this set the server is authoritative for it on every
    /// reconcile (so a removal sticks); cleared on logout so the next
    /// sign-in migrates every country afresh.
    private var hiddenFilmsMigratedCountries: Set<String> = []
    /// Slugs of split cities whose first-visit area picker the user has already
    /// completed, so it shows once per city (never on a flat city). Device-local.
    private(set) var areaPickerSeenCities: Set<String> = []
    /// True while the city gate must present the country's list instead of
    /// offering a located city. Set when the user picks a country themselves:
    /// they have just said which country they want, and answering that with
    /// "you're near Poznań" offers the very thing they navigated away from.
    /// Cleared by `setCity(_:)`, however the city was reached.
    private(set) var awaitingExplicitCityPick: Bool = false
    /// The selected country (see `Country`) — which deployment the app talks
    /// to. Defaults to Poland until the user picks otherwise. Persisted via
    /// `CountrySelection` (same `store`) so it's readable at launch by
    /// `kinowoBaseURL`.
    private(set) var selectedCountry: Country
    /// The selected UI language — fully independent of `selectedCountry` (see
    /// `LanguageSelection`). Resolved at init from the persisted pick, else
    /// device-preferred, else English — the storefront-informed fallback is
    /// primed asynchronously by `KinowoApp` for the *next* launch, since
    /// StoreKit's lookup can't run inside this synchronous initializer.
    private(set) var selectedLanguage: String

    /// See `PreferencesEditListener`.
    @ObservationIgnored weak var editListener: PreferencesEditListener?

    private let store: UserDefaults
    /// Builds before per-country sets kept ONE device-wide set here; `init`
    /// folds it into the country it was made in (see `settleLegacyHiddenFilms`).
    private let kHiddenLegacy  = "hiddenFilms"
    private let kHiddenPrefix  = "hiddenFilms_"
    private let kDisabled      = "disabledCinemas"
    private let kSwiped        = "swipedScreens"
    private let kHintDate      = "swipeHintShownDate"
    private let kCity          = "selectedCity"
    private let kSwitchPrompt  = "citySwitchPromptKey"
    private let kHiddenFilmsMigrated = "hiddenFilmsMigratedCountries"
    private let kHiddenFilmsETags        = "hiddenFilmsETags"
    private let kHiddenFilmsLastModified = "hiddenFilmsLastModified"
    /// Written by builds whose device-wide set needed to remember which
    /// country it mirrored; only ever removed now.
    private let kHiddenFilmsMirroredLegacy = "hiddenFilmsMirroredCountry"
    private let kAreaSeen       = "areaPickerSeenCities"
    private let kPendingLanguage = "pendingLanguagePush"
    private let kPendingHiddenPrefix = "pendingHiddenFilmsChanges_"
    private let kExplicitPick   = "awaitingExplicitCityPick"
    private let kPosterPurgeDay = "posterPurgeLastDay"

    init(store: UserDefaults = .standard, launch: LaunchEnvironment = .empty) {
        self.store = store
        disabledCinemas     = Self.stringSet(store, kDisabled)
        hasSwipedScreens    = store.bool(forKey: kSwiped)
        swipeHintShownDate  = Self.text(store, kHintDate)
        selectedCity        = store.string(forKey: kCity)
        citySwitchPromptKey = store.string(forKey: kSwitchPrompt)
        hiddenFilmsMigratedCountries = Self.stringSet(store, kHiddenFilmsMigrated)
        awaitingExplicitCityPick = store.bool(forKey: kExplicitPick)
        areaPickerSeenCities = Self.stringSet(store, kAreaSeen)
        selectedCountry     = CountrySelection.current(store)
        selectedLanguage    = LanguageSelection.resolve(storefrontCountry: nil, defaults: store)
        settleLegacyHiddenFilms()
        hiddenFilms         = hiddenFilms(country: selectedCountry.code)

        #if DEBUG
        // UI tests force the first-launch city gate by ignoring any persisted
        // city, so the gate's buttons can be measured on a deterministic screen.
        if launch.isSet("KINOWO_CLEAR_CITY") {
            selectedCity = nil
        }
        #endif
    }

    /// Hide/unhide/clear-all act on the country being browsed.
    func hide(_ title: String) {
        setHiddenFilms(hiddenFilms.union([title]), country: selectedCountry.code)
        editListener?.hiddenFilmsEdited(.hidden(title))
    }

    func unhide(_ title: String) {
        setHiddenFilms(hiddenFilms.subtracting([title]), country: selectedCountry.code)
        editListener?.hiddenFilmsEdited(.unhidden(title))
    }

    func unhideAll() {
        setHiddenFilms([], country: selectedCountry.code)
        editListener?.hiddenFilmsEdited(.clearedAll)
    }

    /// Replace the whole excluded-cinemas set — the single writer. The Filtry
    /// sheet's "Kina" section works the new set out via `CinemaFilterSection`
    /// (which keeps other cities' entries intact); `StateSyncService`, the
    /// `?cinema=` deep link and the first-visit area picker write here too.
    func setDisabledCinemas(_ s: Set<String>) {
        disabledCinemas = s
        store.set(Array(disabledCinemas), forKey: kDisabled)
    }

    /// Mark a split city's first-visit area picker as completed (shows once).
    func markAreaPickerSeen(_ slug: String) {
        guard !areaPickerSeenCities.contains(slug) else { return }
        areaPickerSeenCities.insert(slug)
        store.set(Array(areaPickerSeenCities), forKey: kAreaSeen)
    }

    /// Forget every country's hidden titles — account deletion, where
    /// `unhideAll` (the browsed country only) would leave the other countries'
    /// sets for the next sign-in's first-login union to upload. Mirrors
    /// Android's `clearAllHiddenFilms`.
    func clearAllHiddenFilms() {
        store.dictionaryRepresentation().keys
            .filter { $0.hasPrefix(kHiddenPrefix) }
            .forEach(store.removeObject(forKey:))
        if !hiddenFilms.isEmpty { hiddenFilms = [] }
    }

    /// `country`'s hidden titles (server code space — `pl`, `uk`, …),
    /// whether or not it is the country being browsed.
    func hiddenFilms(country: String) -> Set<String> {
        Self.stringSet(store, kHiddenPrefix + country)
    }

    /// Replace `country`'s whole hidden-films set — used by `StateSyncService`
    /// when the server is authoritative (mirror the remote set, dropping
    /// local-only entries the user removed elsewhere). Updates the published
    /// `hiddenFilms` only when `country` is the one being browsed.
    func setHiddenFilms(_ s: Set<String>, country: String) {
        store.set(Array(s), forKey: kHiddenPrefix + country)
        if country == selectedCountry.code, hiddenFilms != s { hiddenFilms = s }
    }

    /// Fold the pre-per-country device-wide set into the country it was made
    /// in — the one selected when this build first launches — unless that
    /// country already has its own set. Idempotent; the legacy key is gone
    /// after the first run.
    ///
    /// Also forgets every stored validator: the device-wide set was reconciled
    /// against whichever country was selected at the time, so no country's
    /// ETag describes what its new bucket holds, and replaying one would draw
    /// a 304 that strands the wrong set. The migrated flags stay, so each
    /// country's next reconcile takes a fresh 200 and REPLACES its bucket.
    private func settleLegacyHiddenFilms() {
        store.removeObject(forKey: kHiddenFilmsMirroredLegacy)
        let key = kHiddenPrefix + selectedCountry.code
        let settlement = Self.legacySettlement(legacy: store.stringArray(forKey: kHiddenLegacy), ownKey: key,
                                               own: OwnSet(stored: store.object(forKey: key)),
                                               forgotten: [kHiddenLegacy, kHiddenFilmsETags, kHiddenFilmsLastModified])
        settlement.writes.forEach { store.set($0.value, forKey: $0.key) }
        settlement.removals.forEach(store.removeObject(forKey:))
    }

    /// Whether a country already keeps its own set.
    enum OwnSet {
        case absent, present
        init(stored: Any?) { self = stored == nil ? .absent : .present }
    }

    /// What folding the device-wide `legacy` set (nil: none stored) into `ownKey` writes and what it forgets: the legacy
    /// set becomes the country's own unless the country already has one (`own`); nothing at all without a legacy set.
    static func legacySettlement(legacy: [String]?, ownKey: String, own: OwnSet,
                                 forgotten: [String]) -> (writes: [String: [String]], removals: [String]) {
        guard let legacy else { return ([:], []) }
        return (own == .present ? [:] : [ownKey: legacy], forgotten)
    }

    /// Whether `country` has completed its one-time local→server hiddenFilms
    /// migration (see `hiddenFilmsMigratedCountries`'s doc comment).
    func isHiddenFilmsMigrated(country: String) -> Bool {
        hiddenFilmsMigratedCountries.contains(country)
    }

    /// Mark `country`'s migration done. Never unmarks a single country —
    /// logout clears ALL of them at once, see `clearHiddenFilmsMigration()`.
    func setHiddenFilmsMigrated(country: String) {
        guard !hiddenFilmsMigratedCountries.contains(country) else { return }
        hiddenFilmsMigratedCountries.insert(country)
        store.set(Array(hiddenFilmsMigratedCountries), forKey: kHiddenFilmsMigrated)
    }

    /// Undo every country's migration flag AND forget every stored
    /// validator — a genuine logout, so the next sign-in (possibly a
    /// different account) migrates every country afresh rather than reusing
    /// this device's previous account's ETags. See `StateSyncService`.
    func clearHiddenFilmsMigration() {
        hiddenFilmsMigratedCountries.removeAll()
        store.removeObject(forKey: kHiddenFilmsMigrated)
        store.removeObject(forKey: kHiddenFilmsETags)
        store.removeObject(forKey: kHiddenFilmsLastModified)
        store.dictionaryRepresentation().keys
            .filter { $0.hasPrefix(kPendingHiddenPrefix) }
            .forEach(store.removeObject(forKey:))
    }

    /// `country`'s local hide/unhide/clear-all edits the server hasn't
    /// accepted yet, oldest first. `StateSyncService` queues each edit here
    /// before sending it and removes it once sent, so one that failed (or
    /// never ran — the app was killed) is re-sent by the next reconcile.
    /// Forgotten on a genuine logout with the rest of the sync state.
    func pendingHiddenFilmsChanges(country: String) -> [HiddenFilmsChange] {
        (store.stringArray(forKey: kPendingHiddenPrefix + country) ?? []).compactMap(HiddenFilmsChange.init(token:))
    }

    func setPendingHiddenFilmsChanges(_ changes: [HiddenFilmsChange], country: String) {
        if changes.isEmpty { store.removeObject(forKey: kPendingHiddenPrefix + country) }
        else { store.set(changes.map(\.token), forKey: kPendingHiddenPrefix + country) }
    }

    /// Forget `country`'s validators, so its next fetch is unconditional.
    func clearHiddenFilmsValidators(country: String) {
        for key in [kHiddenFilmsETags, kHiddenFilmsLastModified] {
            var values = Self.stringMap(store, key)
            values[country] = nil
            store.set(values, forKey: key)
        }
    }

    /// The stored `(ETag, Last-Modified)` pair for `country`'s last known
    /// hiddenFilms fetch/write, or `(nil, nil)` if this device has never
    /// synced that country. Fed back as `If-None-Match`/`If-Modified-Since`
    /// on the next conditional fetch.
    func hiddenFilmsValidators(country: String) -> (etag: String?, lastModified: String?) {
        (Self.stringMap(store, kHiddenFilmsETags)[country], Self.stringMap(store, kHiddenFilmsLastModified)[country])
    }

    /// Store the validators a fetch or write just returned for `country`, so
    /// the NEXT fetch can take the conditional-GET fast path.
    func setHiddenFilmsValidators(country: String, etag: String, lastModified: String) {
        for (key, value) in [(kHiddenFilmsETags, etag), (kHiddenFilmsLastModified, lastModified)] {
            var values = Self.stringMap(store, key)
            values[country] = value
            store.set(values, forKey: key)
        }
    }

    /// The strings stored under `key` as a set — empty when none are.
    private static func stringSet(_ store: UserDefaults, _ key: String) -> Set<String> {
        Set(store.stringArray(forKey: key) ?? [])
    }

    /// The string stored under `key` — empty when none is.
    private static func text(_ store: UserDefaults, _ key: String) -> String {
        store.string(forKey: key) ?? ""
    }

    /// The string-to-string dictionary stored under `key` — empty when none is.
    private static func stringMap(_ store: UserDefaults, _ key: String) -> [String: String] {
        store.dictionary(forKey: key) as? [String: String] ?? [:]
    }

    func markSwiped() {
        guard !hasSwipedScreens else { return }
        hasSwipedScreens = true
        store.set(true, forKey: kSwiped)
    }

    func markSwipeHintShown(_ day: String) {
        swipeHintShownDate = day
        store.set(day, forKey: kHintDate)
    }

    func setCity(_ slug: String) {
        // The gate is satisfied however the city was reached, so an
        // explicit-pick request never outlives the gate that asked for it.
        // Cleared before the guard: a re-pick of the same slug still ends it.
        clearExplicitCityPick()
        guard selectedCity != slug else { return }
        selectedCity = slug
        store.set(slug, forKey: kCity)
        // No cinema reset needed: `disabledCinemas` is global and scoped to the
        // current city at read time, so the new city simply starts with none of
        // its own cinemas excluded.
    }

    /// Clear the selected city, re-gating the app to the city chooser. Used by
    /// the in-app country switch: the old city may not exist under the new
    /// country's deployment, so drop it and let the gate re-ask — the same state
    /// the app starts in before a city is chosen. No-op when no city is set.
    func clearCity() {
        guard selectedCity != nil else { return }
        selectedCity = nil
        store.removeObject(forKey: kCity)
    }

    func setCitySwitchPromptKey(_ key: String) {
        guard citySwitchPromptKey != key else { return }
        citySwitchPromptKey = key
        store.set(key, forKey: kSwitchPrompt)
    }

    /// Persist the chosen country. The caller re-points the repertoire/details
    /// stores (`use(country:)`) so new fetches hit the new deployment. The UI
    /// language is unaffected — it's a fully independent preference (see
    /// `setLanguage`), so switching country never changes what the user reads.
    func setCountry(_ country: Country) {
        guard selectedCountry != country else { return }
        selectedCountry = country
        CountrySelection.select(country, in: store)
        hiddenFilms = hiddenFilms(country: country.code)
        // The user just said which country they want, so let them say which
        // city too: the re-gated app offers that country's list rather than
        // whatever city the device happens to sit near.
        awaitExplicitCityPick()
    }

    /// The day the once-a-day poster-cache purge last ran, nil before the first.
    var posterPurgeDay: String? { store.string(forKey: kPosterPurgeDay) }

    func recordPosterPurge(day: String) { store.set(day, forKey: kPosterPurgeDay) }

    /// Force `AppleLanguages` for the next launch to the language resolved now
    /// (explicit pick, else device, else `storefrontCountry`'s, else English).
    func primeNextLaunchLanguage(storefrontCountry: String?) {
        store.set([LanguageSelection.resolve(storefrontCountry: storefrontCountry, defaults: store)],
                  forKey: "AppleLanguages")
    }

    /// Persist an explicit language pick. iOS reads `AppleLanguages` at
    /// process start, so the bundle switch fully lands on the next launch;
    /// the in-session locale is injected at the root via
    /// `.environment(\.locale)`, keyed off `selectedLanguage`.
    func setLanguage(_ code: String) {
        guard selectedLanguage != code else { return }
        selectedLanguage = code
        LanguageSelection.select(code, in: store)
        editListener?.languageChanged(to: code)
    }

    /// The persisted EXPLICIT language pick, or nil if the user has never
    /// made one. Unlike `selectedLanguage` — always resolved to a real value
    /// via the device/storefront fallback, never nil — this distinguishes
    /// "chose one" from "still on the resolved default", which
    /// `StateSyncService` needs: pushing a resolved default up would stamp
    /// it on the account the first time a signed-in visitor merely opens the
    /// app, before they have ever touched the language picker.
    var explicitLanguage: String? { LanguageSelection.explicit(store) }

    /// A language pick the account hasn't confirmed yet (see
    /// `StateSyncService.pendingLanguage`). Persisted so a push that failed —
    /// or never ran because the app was killed inside the debounce — is still
    /// retried after a relaunch instead of losing to the account's older value.
    var pendingLanguagePush: String? { store.string(forKey: kPendingLanguage) }

    func setPendingLanguagePush(_ code: String?) {
        if let code { store.set(code, forKey: kPendingLanguage) } else { store.removeObject(forKey: kPendingLanguage) }
    }

    /// Ask the city gate for an explicit pick rather than a located offer.
    func awaitExplicitCityPick() {
        guard !awaitingExplicitCityPick else { return }
        awaitingExplicitCityPick = true
        store.set(true, forKey: kExplicitPick)
    }

    private func clearExplicitCityPick() {
        guard awaitingExplicitCityPick else { return }
        awaitingExplicitCityPick = false
        store.removeObject(forKey: kExplicitPick)
    }
}
