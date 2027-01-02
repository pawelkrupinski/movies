import Foundation
#if canImport(KinowoCore)
@testable import KinowoCore
#endif

/// The app's historical default zone, and the fallback for a country whose
/// catalog entry carries no `timezone` (an older bundled seed, or a future
/// country the server hasn't tagged yet). File-private here because the SPM
/// `KinowoCore` module — which owns the public `TimeZone.warsaw` used by the
/// pruning helpers — isn't a dependency of the `KinowoAuth` target that compiles
/// this file; in the single-module Xcode app both simply coexist.
private let warsawZone = TimeZone(identifier: "Europe/Warsaw") ?? .current

/// A country the app can serve. Each country is its own web deployment
/// (`baseURL`) serving its own localized `/{city}/api/repertoire` +
/// `/{city}/api/details`, and carries that deployment's own default UI
/// `languageCode` (the server's `/api/catalog` value). The APP no longer
/// forces this when the country is selected — the UI language is a fully
/// independent preference, see `LanguageSelection` — but the field stays on
/// the model since it mirrors the Android `Country` registry one-for-one and
/// still describes each deployment's own site language.
///
/// Pure Foundation — no SwiftUI / UIKit — so it lives in `KinowoCore` and the
/// registry logic is unit-tested cross-platform (`swift test` on Linux CI).
/// Mirrors the Android `Country` registry one-for-one so the two apps agree on
/// the set of countries, their base URLs, and their forced languages.
struct Country: Codable, Hashable {
    /// Server country code, e.g. `pl`, `uk` — the single code space the catalog
    /// keys on (cities carry the same code). Also the persisted selection key.
    let code: String
    /// The country's own native name (`"Polska"`, `"Deutschland"`, `"España"`) —
    /// historically what the country picker rendered verbatim, so a British
    /// user browsing in English still saw "Deutschland" for Germany. The
    /// picker now looks the name up through the `country.<code>` catalog key
    /// instead, so it follows the resolved UI language like everything else in
    /// `LanguageSelection`. This field stays on the model because it mirrors
    /// the Android `Country` registry one-for-one and `CountryDTO.toCountry()`
    /// still decodes the catalog payload's `name` straight into it, but no
    /// production code reads it for display any more.
    let displayName: String
    /// BASE URL of this country's web deployment — scheme + host for a country
    /// that owns its domain (`https://kinowo.net`), plus a country segment for
    /// one that shares the brand domain with its siblings
    /// (`https://showtimes.cc/uk`). Every repertoire/details/auth request is
    /// built on it by appending `/{city}/api/...`, so the segment rides along
    /// with no call site knowing it is there.
    let baseURL: URL
    /// BCP-47 primary language subtag forced as the app language when selected.
    let languageCode: String
    /// The country's local IANA zone (e.g. `Europe/London`), from the catalog's
    /// per-country `timezone`. Past-showtime pruning and the Dziś/Jutro day
    /// buckets reason in this zone, so a London show disappears on London time,
    /// not Warsaw. Defaults to Warsaw when the source omits it.
    let timeZone: TimeZone
    /// The two `Showtime.format` tokens this country's sources mark a subtitled
    /// and a dubbed screening with, from the catalog's per-country
    /// `versionTokens`. The Filtry "version" picker offers exactly this pair and
    /// a deep link's `?lang=` is accepted only from it — the filter matches a
    /// LITERAL token, so a pair spelled for another country matches nothing,
    /// which is what Germany (`OmU`/`DF`) and Spain (`VOSE`/`DOB`) shipped with
    /// while both apps hardcoded Poland's. Defaults to Poland's pair when the
    /// source omits the field (a cached catalog that predates it).
    let versionTokens: VersionTokens

    init(code: String, displayName: String, baseURL: URL, languageCode: String,
         timeZone: TimeZone = warsawZone, versionTokens: VersionTokens = .poland) {
        self.code = code
        self.displayName = displayName
        self.baseURL = Self.uiTestServer ?? baseURL
        self.languageCode = languageCode
        self.timeZone = timeZone
        self.versionTokens = versionTokens
    }

    /// UI-test seam: `KINOWO_UITEST_SERVER` (DEBUG builds only) stands in for EVERY deployment's
    /// `baseURL`, so the app's real network path -- catalog, repertoire, details -- runs against
    /// the test runner's own local server instead of production (RepertoireLaunchUITests). Read
    /// here because every `Country` the app holds is built by this init, from `all` or from a
    /// catalog row (`CountryDTO.toCountry`). Release builds never read it.
    static var uiTestServer: URL? {
        #if DEBUG
        ProcessInfo.processInfo.environment["KINOWO_UITEST_SERVER"].flatMap(URL.init(string:))
        #else
        nil
        #endif
    }

    /// Compile-time FALLBACK registry, used only until the bundled/fetched
    /// catalog loads (and if that ever fails to decode). The live registry is the
    /// `/api/catalog` payload the `CatalogStore` publishes. Poland is first (the
    /// default). Codes match the server (`pl`/`uk`/`de`/`us`/`es`).
    static let all: [Country] = [
        Country(
            code: "pl",
            displayName: "Polska",
            baseURL: URL(literal: "https://kinowo.net"),
            languageCode: "pl",
            timeZone: TimeZone(identifier: "Europe/Warsaw") ?? warsawZone,
            versionTokens: .poland
        ),
        Country(
            code: "uk",
            displayName: "United Kingdom",
            baseURL: URL(literal: "https://showtimes.cc/uk"),
            languageCode: "en",
            timeZone: TimeZone(identifier: "Europe/London") ?? warsawZone,
            versionTokens: VersionTokens(subtitled: "SUB", dubbed: "DUB")
        ),
        Country(
            code: "de",
            displayName: "Deutschland",
            baseURL: URL(literal: "https://showtimes.cc/de"),
            languageCode: "de",
            timeZone: TimeZone(identifier: "Europe/Berlin") ?? warsawZone,
            versionTokens: VersionTokens(subtitled: "OmU", dubbed: "DF")
        ),
        Country(
            code: "us",
            displayName: "United States",
            baseURL: URL(literal: "https://showtimes.cc/us"),
            languageCode: "en",
            // The US spans six zones, so no single one is "the country's". This
            // nominal Eastern value only matters in the window before the
            // catalog loads; the live payload's per-country `timezone` (derived
            // server-side from the first US region) replaces it immediately.
            timeZone: TimeZone(identifier: "America/New_York") ?? warsawZone,
            versionTokens: VersionTokens(subtitled: "SUB", dubbed: "DUB")
        ),
        Country(
            code: "es",
            displayName: "España",
            baseURL: URL(literal: "https://showtimes.cc/es"),
            languageCode: "es",
            // Peninsular Spain. The Canary provinces run an hour behind on
            // Atlantic/Canary; like the US entry above this nominal value only
            // matters before the catalog loads, and the live payload's
            // per-country `timezone` replaces it immediately.
            timeZone: TimeZone(identifier: "Europe/Madrid") ?? warsawZone,
            versionTokens: VersionTokens(subtitled: "VOSE", dubbed: "DOB")
        ),
    ]

    /// Fallback when the user hasn't picked a country: Poland.
    static let `default` = all[0]

    /// The country for `code` in the fallback registry, or `default` when nil /
    /// unknown. Bootstrap only (e.g. `kinowoBaseURL` at launch, before the
    /// catalog loads); live lookups use the `CatalogStore`'s countries.
    static func byCode(_ code: String?) -> Country {
        all.first { $0.code == normalizeCode(code) } ?? .default
    }

    /// Map a legacy persisted selection code to the current server code space.
    /// Earlier builds stored ISO codes (`PL`/`GB`/`US`); the catalog keys on
    /// `pl`/`uk`/`us`.
    /// Applied wherever a persisted code is read so an upgrade keeps the user's
    /// country without a migration write (the next selection persists the new code).
    static func normalizeCode(_ code: String?) -> String? {
        switch code {
        case "PL": return "pl"
        case "GB": return "uk"
        case "US": return "us"
        default:   return code
        }
    }
}

/// Registry lookups over a catalog's country list — the live list the
/// `CatalogStore` holds (fetched or seeded), so a country added server-side
/// appears without an app update.
extension Array where Element == Country {
    /// The country for `code`, or `nil` when absent (e.g. a decommissioned one
    /// the user still has selected — the caller then falls back to the default).
    func withCode(_ code: String?) -> Country? { first { $0.code == code } }

    /// Whether an in-app country switcher is worth showing (more than one
    /// deployed country). With one there's nothing to switch to.
    var isSwitchable: Bool { count > 1 }
}

/// Wire shape of one country in the `/api/catalog` payload (`{code,name,baseUrl,
/// language,brand}`). Decoded then mapped to [Country]; `brand` is ignored (the
/// apps render no brand text). A row with an unparseable `baseUrl` is dropped.
struct CountryDTO: Decodable {
    let code: String
    let name: String
    let baseUrl: String
    let language: String
    /// IANA zone id, e.g. `Europe/London`. Optional so an older bundled seed
    /// (or a server that predates the field) still decodes — it then falls back
    /// to Warsaw, exactly the pre-fix behaviour.
    let timezone: String?
    /// `{subtitled,dubbed}` — the country's version-filter pair. Optional for
    /// the same reason as `timezone`: a cached catalog that predates the field
    /// still decodes, and then gets Poland's pair, exactly what both apps
    /// hardcoded before.
    let versionTokens: VersionTokens?

    func toCountry() -> Country? {
        guard let url = URL(string: baseUrl) else { return nil }
        let zone = timezone.flatMap { TimeZone(identifier: $0) } ?? warsawZone
        return Country(code: code, displayName: name, baseURL: url, languageCode: language,
                       timeZone: zone, versionTokens: versionTokens ?? .poland)
    }
}

/// A country's subtitled/dubbed `Showtime.format` pair — see
/// `Country.versionTokens`. Its wire shape is the catalog's `versionTokens`
/// object verbatim, so it decodes straight off the country row.
struct VersionTokens: Codable, Hashable {
    let subtitled: String
    let dubbed: String

    /// Poland's pair — the historical hardcoded one, and the fallback for a
    /// catalog row that omits the field.
    static let poland = VersionTokens(subtitled: "NAP", dubbed: "DUB")

    /// The values a `?lang=` deep-link parameter may take for this country.
    var accepted: Set<String> { [subtitled, dubbed] }
}
