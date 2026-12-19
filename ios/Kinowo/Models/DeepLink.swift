import Foundation

/// A parsed deep link into the app.
///
/// The grammar mirrors the web URLs one-for-one so the SAME links — on either
/// public host (`kinowo.net`, and `showtimes.cc` where the country is a leading
/// path segment) — open the app via Universal Links, including the
/// copy-to-clipboard filter links, whose query string we decode back into
/// `DeepLinkFilters`. The `kinowo://` custom scheme is accepted too (host =
/// city slug), so an internal or fallback link works without the
/// associated-domain round trip.
///
///   https://kinowo.net/poznan/                     → city
///   https://kinowo.net/poznan/?dim=2D&genre=Komedia → city + filters
///   https://kinowo.net/poznan/movie/oppenheimer      → city + film detail
///   https://kinowo.net/poznan/movie?title=Oppenheimer → the same, legacy form
///   https://showtimes.cc/uk/london/                 → city (UK deployment)
///   https://showtimes.cc/us/california/film/dune    → film (US deployment)
///   kinowo://poznan/                                    → city (custom scheme)
///   kinowo://poznan/movie/oppenheimer                    → film (custom scheme)
///
/// Pure Foundation so it lives in `KinowoCore` and is unit-tested on Linux CI.
struct DeepLink: Equatable {
    let citySlug: String
    /// Set for the legacy `/:city/movie?title=…` form; the title is the film's
    /// identity (its `id`), matched against the loaded repertoire once it
    /// arrives. Links minted before the slug switch — and by app builds still
    /// in the wild — carry this, so it stays supported.
    let filmTitle: String?
    /// Set for the canonical `/:city/movie/{slug}` form, matched against the
    /// `slug` each film carries from `/api/repertoire`.
    let filmSlug: String?
    let filters: DeepLinkFilters
    /// The country the link's city belongs to: the one its URL names
    /// (`showtimes.cc/us/…`, `kinowo.net/…` → `pl`), else the one resolved for
    /// its slug. Every country owns its own slugs, so `/uk/york/` and
    /// `/us/york/` are two cities.
    let countryCode: String

    /// One change opening a link makes to what the app points at.
    enum Move: Equatable {
        /// The link is on another country's deployment: switch to it (and re-point the stores there).
        case country(code: String)
        /// The link's city is not the chosen one.
        case city(slug: String)
    }

    /// What opening this link changes, in the order to do it: the country first — a city resolves
    /// against its own country's catalog — then the city, each only when the link differs from what is chosen.
    func moves(selectedCountry: String, selectedCity: String?) -> [Move] {
        (countryCode == selectedCountry ? [] : [.country(code: countryCode)])
            + (citySlug == selectedCity ? [] : [.city(slug: citySlug)])
    }

    /// Every public HOST the site answers on — a link on any of them opens the
    /// app. Two, not five: Poland owns kinowo.net, and the four Showtimes
    /// countries share showtimes.cc, told apart by a leading path segment rather
    /// than a subdomain. Mirrors the `baseURL` hosts of `Country.all`; keep in
    /// sync when a country is added. (`Country` lives in a different SPM target,
    /// so this can't derive from `Country.all` directly.)
    static let webHosts: Set<String> = [
        "kinowo.net", "www.kinowo.net",
        "showtimes.cc", "www.showtimes.cc",
    ]

    /// Leading path segments that name a COUNTRY rather than a city, on a host
    /// several countries share (`showtimes.cc/uk/kent/`). Dropped before the
    /// city is read, and only when the segment isn't itself a known city — so a
    /// country whose city list ever gained a slug like "us" still resolves.
    /// Mirrors the non-empty `Country.pathPrefix`es on the server.
    static let countryPathSegments: Set<String> = ["uk", "de", "us", "es"]
    /// Reserved custom-scheme host already used for the OAuth callback — never a
    /// city, so never a navigation deep link.
    static let reservedSchemeHosts: Set<String> = ["auth-done"]

    /// Parse a Universal Link / custom-scheme URL into a destination, or `nil`
    /// when it isn't a recognisable city link. Returning `nil` (rather than a
    /// best guess) lets `onOpenURL` no-op on anything unexpected instead of
    /// navigating somewhere wrong.
    ///
    /// The link resolves WITHIN a country of `cities` (the app passes the live
    /// catalog's; the default is the compile-time `City.all`): the one its URL
    /// names, else — a bare `showtimes.cc` slug, a `kinowo://` link — the country
    /// `bareSlugOwners` (the catalog's copy of the server's old-owner table)
    /// names, else the first in `cities`' order that answers to it, as the
    /// server's `Country.bareSlugTarget` (`resolve`). An unknown first segment
    /// (`/auth/…`, `/uptime`, a city the catalog doesn't know) is rejected so we
    /// never treat a non-city path as a city; a slug the web now redirects (a
    /// retired page, a renamed metro — `City.slugsLeadingHere`) opens the city
    /// answering at it, as the server's 301 would have sent a browser.
    ///
    /// `languageTokensOfCountry` answers, for the resolved country, the `?lang=`
    /// values its version filter can match — the country's own subtitled/dubbed
    /// pair, which is `OmU`/`DF` in Germany and `NAP`/`DUB` in Poland. The app
    /// passes the live catalog's lookup (`CatalogStore.versionTokens(ofCountry:)`);
    /// the default is Poland's pair, the one every link was checked against
    /// before the catalog carried the field. (`Country` lives in another SPM
    /// target, so the pair arrives as bare strings.)
    ///
    /// `genreSpellings` is the catalog's genre table (`GenreSpellings`): a
    /// `?genre=` the web minted under an old spelling reads as its genre.
    static func parse(_ url: URL,
                      cities: [City] = City.all,
                      bareSlugOwners: [String: String] = [:],
                      genreSpellings: GenreSpellings = GenreSpellings(),
                      languageTokensOfCountry: (String) -> Set<String> = { _ in DeepLinkFilters.polishLanguageTokens })
        -> DeepLink? {
        guard let components = URLComponents(url: url, resolvingAgainstBaseURL: false),
              let scheme = components.scheme?.lowercased(),
              let place = place(of: components, scheme: scheme, slugs: Set(cities.map(\.slug)))
        else { return nil }

        guard let (country, city) = resolve(place.linked, named: place.named, owners: bareSlugOwners, in: cities)
        else { return nil }

        // `movie` is the current spelling; `film` was its address before the
        // rename and is still minted by installed app builds and every link
        // shared before it, so both open the detail screen. The server 301s the
        // old one, but a Universal Link never reaches the server.
        let isFilm = place.trailing.first == "movie" || place.trailing.first == "film"
        // `/movie/{slug}` is the canonical form; `/movie?title=…` the legacy one.
        // Both are parsed: a link shared from an older app build, or one saved
        // from the web before the switch, must still open the right film.
        let filmSlug: String? = isFilm ? place.trailing.dropFirst().first : nil
        let filmTitle: String? = isFilm
            ? components.queryItems?.first(where: { $0.name == "title" })?.value
            : nil

        return DeepLink(
            citySlug: city,
            filmTitle: filmTitle.flatMap { $0.isEmpty ? nil : $0 },
            filmSlug: filmSlug.flatMap { $0.isEmpty ? nil : $0 },
            filters: DeepLinkFilters(queryItems: components.queryItems ?? [],
                                     languageTokens: languageTokensOfCountry(country),
                                     genreSpellings: genreSpellings),
            countryCode: country
        )
    }

    /// Where a link points before the catalog is asked: the slug it names, the
    /// path segments that follow it (e.g. `["movie"]`) and the country the URL
    /// itself names, where it names one.
    private struct Place {
        let linked: String
        let trailing: [String]
        let named: String?
    }

    private static func place(of components: URLComponents, scheme: String, slugs: Set<String>) -> Place? {
        switch scheme {
        case "https", "http": return webPlace(of: components, slugs: slugs)
        case "kinowo": return schemePlace(of: components)
        default: return nil
        }
    }

    private static func webPlace(of components: URLComponents, slugs: Set<String>) -> Place? {
        guard let host = components.host?.lowercased(), webHosts.contains(host) else { return nil }
        var named: String? = host.hasSuffix("kinowo.net") ? "pl" : nil
        var segments = pathSegments(components.path)
        if let first = segments.first,
           countryPathSegments.contains(first), !slugs.contains(first) || segments.count > 1 {
            named = first
            segments = Array(segments.dropFirst())
        }
        guard let first = segments.first else { return nil }
        return Place(linked: first, trailing: Array(segments.dropFirst()), named: named)
    }

    private static func schemePlace(of components: URLComponents) -> Place? {
        guard let host = components.host?.lowercased(), !reservedSchemeHosts.contains(host) else { return nil }
        return Place(linked: host, trailing: pathSegments(components.path), named: nil)
    }

    /// `(country, city slug)` for a link's slug: within the country the URL
    /// names, else the one `owners` (the server's old-owner table) names, else the
    /// first in `cities`' order that answers to it. A country answers as a city, or
    /// through another of its slugs (`City.slugsLeadingHere`: a retired page, a
    /// town, a qualified slug), which opens the city the server's 301 would send a
    /// browser to.
    static func resolve(_ slug: String, named: String?, owners: [String: String] = [:],
                        in cities: [City]) -> (String, String)? {
        func answer(_ code: String) -> (String, String)? {
            let own = cities.inCountry(code)
            if own.contains(where: { $0.slug == slug }) { return (code, slug) }
            return own.first(where: { $0.slugsLeadingHere.contains(slug) }).map { (code, $0.slug) }
        }
        if let owner = named ?? owners[slug] { return answer(owner) }
        var order: [String] = []
        for code in cities.map(\.country) where !order.contains(code) { order.append(code) }
        return order.lazy.compactMap(answer).first
    }

    private static func pathSegments(_ path: String) -> [String] {
        path.split(separator: "/").map(String.init)
    }
}

/// The catalog's genre table (`/api/catalog`'s `genres`: each master genre's id
/// -> every spelling the server folds into it, its display names first). A link
/// the web minted while venues printed their own spelling (`?genre=przygoda`)
/// would 301 on the web onto the deployment's name ("Przygodowy"), but a link
/// the app claims never reaches that redirect: read through this table it keeps
/// every spelling of its genre, so it matches the served name. Matched
/// case-insensitively, as the server does. Empty (an older server's catalog):
/// every link value is taken as it is.
struct GenreSpellings: Equatable {
    private let byId: [String: [String]]
    private let idOf: [String: String]

    init(_ table: [String: [String]] = [:]) {
        byId = table
        var ids: [String: String] = [:]
        for (id, spellings) in table { for s in spellings { ids[s.lowercased()] = id } }
        idOf = ids
    }

    /// `linked`, each value followed by the other spellings of its genre; a value
    /// no genre claims stays as it is.
    func expanded(_ linked: [String]) -> [String] {
        var out: [String] = []
        for value in linked {
            for s in [value] + (idOf[value.lowercased()].flatMap { byId[$0] } ?? []) where !out.contains(s) { out.append(s) }
        }
        return out
    }
}

/// What a link says of the IMAX-only filter: no `imax` param (leave the user's choice alone), `imax=1`, or any other value.
enum ImaxParam: Equatable { case absent, on, off }

/// The filter state a link can carry, decoded from the query string the web's
/// `buildShareURL()` emits. Scalar axes (`date`, `q`, `dim`, `lang`, `imax`,
/// `from`, `sort`) map straight onto the app's filter state. The multi-value
/// axes (`country` / `genre` / `director` / `cast` / `room`) and `cinema` are
/// stored as the web emits them — the INCLUSION set of values to KEEP — and
/// converted to the app's exclusion model via `excluded(_:universe:)` once the
/// repertoire (hence the value universe) is known.
struct DeepLinkFilters: Equatable {
    var date: DateFilter?
    var query: String?
    var dimension: String?     // "2D" | "3D"
    var language: String?      // one of the linked country's version tokens ("NAP" | "DUB" in Poland)
    var imax: ImaxParam = .absent
    var fromHour: Int?
    var fromMinute: Int?
    var sort: SortOption?

    var includedCountries: [String] = []
    var includedGenres: [String] = []
    var includedDirectors: [String] = []
    var includedCast: [String] = []
    /// `nil` = the `cinema` param was absent (leave the user's cinema choice
    /// alone); non-nil = the explicit set of ENABLED cinemas to keep.
    var enabledCinemas: [String]?

    static let empty = DeepLinkFilters()

    /// Poland's subtitled/dubbed pair — what `?lang=` was checked against for
    /// every country before the catalog named each country's own.
    static let polishLanguageTokens: Set<String> = ["NAP", "DUB"]

    var isEmpty: Bool { self == DeepLinkFilters.empty }

    init() {}

    /// `languageTokens` is the set `?lang=` may take — the linked country's
    /// version pair; anything else is dropped like any other garbage value.
    /// `genreSpellings` reads each `?genre=` as every spelling of its genre.
    init(queryItems: [URLQueryItem], languageTokens: Set<String> = polishLanguageTokens,
         genreSpellings: GenreSpellings = GenreSpellings()) {
        func first(_ key: String) -> String? {
            queryItems.first(where: { $0.name == key })?.value.flatMap { $0.isEmpty ? nil : $0 }
        }
        // Repeated params AND legacy comma-lists both flatten to one set, so an
        // old `?genre=A,B` link narrows the same as a fresh `?genre=A&genre=B`.
        func all(_ key: String) -> [String] {
            queryItems.filter { $0.name == key }
                .compactMap(\.value)
                .flatMap { $0.split(separator: ",").map(String.init) }
        }

        date = first("date").flatMap(DeepLinkFilters.parseDate)
        query = first("q")
        dimension = first("dim").flatMap { ["2D", "3D"].contains($0) ? $0 : nil }
        language = first("lang").flatMap { languageTokens.contains($0) ? $0 : nil }
        imax = !queryItems.contains { $0.name == "imax" } ? .absent : (first("imax") == "1" ? .on : .off)
        if let from = first("from"), let parsed = DeepLinkFilters.parseFrom(from) {
            fromHour = parsed.hour
            fromMinute = parsed.minute
        }
        sort = first("sort").flatMap(SortOption.init(rawValue:))

        includedCountries = all("country")
        includedGenres = genreSpellings.expanded(all("genre"))
        includedDirectors = all("director")
        includedCast = all("cast")
        enabledCinemas = queryItems.contains { $0.name == "cinema" } ? all("cinema") : nil
    }

    /// The `FormatFilter` these scalar axes describe (the multi-value axes are
    /// applied separately as exclusions). Absent axes fall back to the supplied
    /// `base` so a link that sets only `dim` doesn't wipe an unrelated axis.
    func formatFilter(base: FormatFilter = .empty) -> FormatFilter {
        var f = base
        if let dimension { f.dimension = dimension }
        if let language { f.language = language }
        switch imax {
        case .absent: break
        case .on: f.imax = true
        case .off: f.imax = false
        }
        if let fromHour {
            f.fromHour = fromHour
            f.fromMinute = fromMinute ?? 0
        }
        return f
    }

    /// Convert one INCLUSION list (values to keep) into the app's EXCLUSION set
    /// given the full universe of values in the loaded repertoire: exclude every
    /// value that isn't in the keep-list. An empty keep-list means "no
    /// constraint" → no exclusions, matching the web's all-checked default.
    func excluded(_ included: [String], universe: Set<String>) -> Set<String> {
        included.isEmpty ? [] : universe.subtracting(included)
    }

    /// The set of cinemas to DISABLE: every known cinema not in the enabled
    /// list. `nil` when the `cinema` param was absent (don't touch the choice).
    func disabledCinemas(allCinemas: Set<String>) -> Set<String>? {
        enabledCinemas.map { allCinemas.subtracting($0) }
    }

    private static func parseDate(_ value: String) -> DateFilter? {
        switch value {
        case "today": return .today
        case "tomorrow": return .tomorrow
        case "week": return .week
        case "anytime": return .anytime
        default:
            let iso = #/^\d{4}-\d{2}-\d{2}$/#
            return value.wholeMatch(of: iso) != nil ? .specific(value) : nil
        }
    }

    private static func parseFrom(_ value: String) -> (hour: Int, minute: Int)? {
        let parts = value.split(separator: ":").map(String.init)
        guard parts.count == 2, let h = Int(parts[0]), let m = Int(parts[1]),
              (0...23).contains(h), (0...59).contains(m) else { return nil }
        return (h, m)
    }
}

/// Title matching for deep links, mirroring the server's
/// `TitleNormalizer.normalize`. The web's film page matches a URL's `?title=`
/// against schedules by normalized title (Arabic→Roman numeral fold,
/// "…Prady 2" ⇄ "…Prady II"), NOT byte-for-byte — the linked title and the
/// stored title diverge for numbered films. The app must match the same way or
/// a deep link to a sequel opens the app but never the film page.
///
/// Keep in sync with `TitleNormalizer.normalize` / its `ArabicToRoman` map.
enum DeepLinkTitle {
    private static let arabicToRoman: [String: String] = [
        "1": "I", "2": "II", "3": "III", "4": "IV", "5": "V",
        "6": "VI", "7": "VII", "8": "VIII", "9": "IX", "10": "X",
        "11": "XI", "12": "XII", "13": "XIII", "14": "XIV", "15": "XV",
        "16": "XVI", "17": "XVII", "18": "XVIII", "19": "XIX", "20": "XX",
    ]

    /// Standalone Arabic numerals → Roman, word by word.
    static func normalize(_ title: String) -> String {
        title.split(separator: " ", omittingEmptySubsequences: false)
            .map { arabicToRoman[String($0)] ?? String($0) }
            .joined(separator: " ")
    }

    /// Whether two titles refer to the same film under the server's normalize.
    static func matches(_ a: String, _ b: String) -> Bool { normalize(a) == normalize(b) }
}
