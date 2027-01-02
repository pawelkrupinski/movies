import Foundation

struct Film: Identifiable, Hashable, Codable {
    var id: String { title }
    let title: String
    /// The film's canonical path segment on the web (`/{city}/movie/{slug}`),
    /// served by `/api/repertoire`. Optional so a build talking to a server
    /// that predates the field still decodes — `FilmShareLink` falls back to
    /// the legacy `?title=` form, which the server still answers (with a 301).
    ///
    /// `var` with a default purely so the synthesized memberwise init keeps the
    /// argument optional — the many fixture `Film(…)` constructions across the
    /// test suites don't care about slugs and shouldn't have to name one.
    var slug: String? = nil
    /// What the search matches besides the title: the original title and, for one in another
    /// script, its romanisation ("大红灯笼高高挂", "da hong deng long gao gao gua"), computed by the
    /// server (`SearchTitles`) so the app needs no transliterator. Optional, with a default, for
    /// the same reasons as `slug`: an older server omits it, and fixtures need not name it.
    var searchTitles: [String]? = nil
    /// Lenient on purpose: a poster URL Foundation refuses is `nil`, not a
    /// failed listing — see `LenientURL`.
    @LenientURL var posterURL: URL?
    /// Chain of alternative poster URLs to try when `posterURL` fails.
    /// Server-side `_movieCard` ships them in source-priority order
    /// (Cinema City after Multikino, then other cinemas, then TMDB,
    /// then IMDb) as a pipe-separated `data-fallbacks` attribute —
    /// cinema CDNs intermittently 403/404 on the bytes themselves
    /// (Cinema City has shipped posterLinks to images they hadn't
    /// uploaded; some cinemas rotate slugs without redirects), so we'd
    /// rather walk through every cinema poster we know before falling
    /// back to TMDB. The web swaps via `onerror`; we do it in
    /// `PosterChainImage`.
    ///
    /// Multikino specifically is fine from residential IPs — phones,
    /// browsers, this app's `AsyncImage` on a user's network all hit
    /// 200. The server-side `PosterProxy.SkipHosts` block exists
    /// because weserv's datacenter egress (and Fly's) lands on
    /// Cloudflare's ASN blocklist; client fetches don't go through
    /// either, so end-users see the poster fine.
    @LenientURLs var fallbackPosterURLs: [URL]
    let runtimeMinutes: Int?
    /// Release year — shown as a `.pill.year` next to runtime, mirroring
    /// the web `_movieCard` / `/movie` title block. Optional because not
    /// every cinema/enrichment source resolves a year.
    let releaseYear: Int?
    /// Genre labels (already in source-priority order from the server).
    /// The web card shows the first three; the `/movie` page shows all.
    let genres: [String]
    /// Age-rating certificate exactly as printed on it (e.g. BBFC "15",
    /// "PG", "12A", "U", "18"). Optional because most films — everything
    /// outside the UK today — carry no certificate, so the server omits
    /// the key; `MetaPillsView` renders the badge only when it's present.
    ///
    /// `var` with a default so the synthesized memberwise init keeps the
    /// argument optional — the fixture `Film(…)` constructions across the
    /// test suites don't name one, mirroring `slug`.
    var ageRating: String? = nil
    let ratings: Ratings
    let countries: [String]
    let directors: [String]
    let cast: [String]
    let showings: [DayShowings]

    /// This film narrowed to `days` for a listing, or `nil` when no day is left. The search
    /// aliases are not carried: the narrowed copy is only displayed, the search already matched.
    func narrowed(to days: [DayShowings]) -> Film? {
        if days.isEmpty { return nil }
        return Film(
            title: title,
            slug: slug,
            posterURL: posterURL,
            fallbackPosterURLs: fallbackPosterURLs,
            runtimeMinutes: runtimeMinutes,
            releaseYear: releaseYear,
            genres: genres,
            ageRating: ageRating,
            ratings: ratings,
            countries: countries,
            directors: directors,
            cast: cast,
            showings: days
        )
    }

    /// Whether the search `query` (any case) is in the title or one of `searchTitles`.
    func matchesSearch(_ query: String) -> Bool {
        let needle = query.lowercased()
        return title.lowercased().contains(needle) || (searchTitles ?? []).contains { $0.lowercased().contains(needle) }
    }

    /// Earliest screening this film still carries, as a sortable
    /// `YYYY-MM-DDTHH:MM` string across every day and cinema — the iOS twin of
    /// the web's `group.dataset.date + 'T' + badge.time` and Android's
    /// `Film.earliestShowing`. The fixed-width ISO layout makes lexicographic
    /// order chronological, so no date parsing is needed.
    ///
    /// It reads `showings` as they stand, which is the whole point: the listing
    /// hands `sorted(by:)` a `filteredFor` copy already pruned to the visible
    /// day / cinemas / formats, so the key is the earliest *visible* showtime,
    /// not the server's global one. A film with no showings left (unreachable
    /// after filtering, but possible for a bare fixture) sorts last.
    var earliestShowing: String {
        showings
            .lazy
            .flatMap { day in day.cinemas.lazy.flatMap { $0.showtimes }.map { "\(day.date)T\($0.time)" } }
            .min() ?? "\u{FFFF}"
    }

    struct Ratings: Hashable, Codable {
        let imdb: Double?
        let imdbURL: URL?
        let metascore: Int?
        let metacriticURL: URL?
        let rottenTomatoes: Int?
        let rottenTomatoesURL: URL?
        let filmweb: Double?
        let filmwebURL: URL?
        /// `true` when `filmwebURL` is the film's own Filmweb page but Filmweb has no
        /// rating yet (a new release). `false` when the key is absent (the server omits it
        /// otherwise, and builds that predate it): the decoder below reads the wire's optional key as a plain flag.
        /// Without it `filmwebURL` can be a search page, which is not worth a pill.
        var filmwebRatingPending: Bool = false

        static let empty = Ratings(
            imdb: nil, imdbURL: nil,
            metascore: nil, metacriticURL: nil,
            rottenTomatoes: nil, rottenTomatoesURL: nil,
            filmweb: nil, filmwebURL: nil
        )

        /// An IMDb id is known (`imdbURL` exists only for one) but there is no score yet.
        var imdbPending: Bool { imdb == nil && imdbURL != nil }

        /// A Filmweb page is known but Filmweb has no score yet.
        var filmwebPending: Bool { filmweb == nil && filmwebRatingPending && filmwebURL != nil }

        /// No pill to draw: no score and no rating-less IMDb / Filmweb link.
        var isEmpty: Bool {
            imdb == nil && metascore == nil && rottenTomatoes == nil && filmweb == nil
                && !imdbPending && !filmwebPending
        }

        /// Equal-weight average of every rating we hold, each normalised to
        /// a 0–10 scale (Metacritic and Rotten Tomatoes are 0–100, so they
        /// divide by 10). Missing sources are skipped — present sources share
        /// the weight equally — and a film with no ratings scores 0. Mirrors
        /// the server's `MovieRecord.weightedRating`; it's the sort key
        /// behind the "Ocena" sort order.
        var weightedRating: Double {
            let normalised: [Double] = [
                imdb,
                filmweb,
                metascore.map { Double($0) / 10.0 },
                rottenTomatoes.map { Double($0) / 10.0 }
            ].compactMap { $0 }
            return normalised.isEmpty ? 0 : normalised.reduce(0, +) / Double(normalised.count)
        }

        /// One-decimal score string for the IMDb / Filmweb pills. Always shows
        /// the tenths place — a whole-number score like 7.0 renders "7.0", not
        /// "7". `String(format:)` is not locale-aware for `%f`, so the separator
        /// is always a dot, matching the web's `f"$r%.1f"` and Android's
        /// `oneDecimal`.
        static func scoreText(_ value: Double) -> String {
            String(format: "%.1f", value)
        }

        /// The IMDb app's `imdb:///title/tt…` deep link, derived from the public
        /// `imdbURL`, or `nil` when that URL carries no recognisable title id.
        /// `RatingBadgesView` opens this first and falls back to `imdbURL` when
        /// the app isn't installed, so the IMDb badge lands inside the app when
        /// it's there and on the web page otherwise. The other sources stay on
        /// their https links: RT/Filmweb already open their apps via the OS's
        /// Universal Links, and Metacritic has no app.
        var imdbAppURL: URL? {
            Ratings.imdbAppURL(from: imdbURL)
        }

        static func imdbAppURL(from webURL: URL?) -> URL? {
            guard let titleID = imdbTitleID(from: webURL) else { return nil }
            return URL(string: "imdb:///title/\(titleID)/")
        }

        /// Extracts the `tt…` IMDb title id from any IMDb URL (e.g.
        /// `https://www.imdb.com/title/tt1234567/`), or `nil` if absent.
        static func imdbTitleID(from webURL: URL?) -> String? {
            guard let s = webURL?.absoluteString,
                  let range = s.range(of: "tt[0-9]+", options: .regularExpression)
            else { return nil }
            return String(s[range])
        }
    }
}

extension Film {
    /// The runtime pill's text: "2h 28min", "2h" on a whole hour, "55min" under an hour.
    /// `test/resources/runtime-format.json` holds it (Android's `formatRuntime` and the web's
    /// `CardFormat.runtimePill` read the same cases).
    static func runtimeText(minutes totalMinutes: Int) -> String {
        let hours = totalMinutes / 60, minutes = totalMinutes % 60
        if hours == 0 { return "\(minutes)min" }
        if minutes == 0 { return "\(hours)h" }
        return "\(hours)h \(minutes)min"
    }
}

extension Film.Ratings {
    /// The wire's optional `filmwebRatingPending` (omitted by the server unless true) read as a plain flag: absent is `false`.
    init(from decoder: Decoder) throws {
        let c = try decoder.container(keyedBy: CodingKeys.self)
        imdb = try c.decodeIfPresent(Double.self, forKey: .imdb)
        imdbURL = try c.decodeIfPresent(URL.self, forKey: .imdbURL)
        metascore = try c.decodeIfPresent(Int.self, forKey: .metascore)
        metacriticURL = try c.decodeIfPresent(URL.self, forKey: .metacriticURL)
        rottenTomatoes = try c.decodeIfPresent(Int.self, forKey: .rottenTomatoes)
        rottenTomatoesURL = try c.decodeIfPresent(URL.self, forKey: .rottenTomatoesURL)
        filmweb = try c.decodeIfPresent(Double.self, forKey: .filmweb)
        filmwebURL = try c.decodeIfPresent(URL.self, forKey: .filmwebURL)
        filmwebRatingPending = try c.decodeIfPresent(Bool.self, forKey: .filmwebRatingPending) ?? false
    }
}

struct DayShowings: Hashable, Codable {
    /// `YYYY-MM-DD` — comparable as a string thanks to ISO layout.
    let date: String
    /// Day-and-date label exactly as the web app renders it in the
    /// DEPLOYMENT's own default language (e.g. "Czwartek 21 maja" on the
    /// Polish deployment) — decoded for wire compatibility, but NOT shown:
    /// it stays wrong once the visitor picks an in-app language other than
    /// the deployment default (`LanguageSelection`). `ShowingsView` derives
    /// the displayed label from `date` instead, via `DateLabel.format`,
    /// which follows the visitor's own picked locale.
    let label: String
    let cinemas: [CinemaShowings]
}

struct CinemaShowings: Hashable, Codable {
    let cinema: String
    let cinemaURL: URL?
    let showtimes: [Showtime]

    /// This cinema-group with only the showtimes `isKept` passes, or `nil` when none is left.
    func keeping(_ isKept: (Showtime) -> Bool) -> CinemaShowings? {
        let kept = showtimes.filter(isKept)
        return kept.isEmpty ? nil : CinemaShowings(cinema: cinema, cinemaURL: cinemaURL, showtimes: kept)
    }
}

struct Showtime: Hashable, Identifiable, Codable {
    var id: String { "\(time)|\(format)|\(bookingURL?.absoluteString ?? "")" }
    /// `HH:MM`.
    let time: String
    /// Space-separated format tokens ("2D NAP", "IMAX 3D", …).
    let format: String
    let room: String?
    let bookingURL: URL?

    /// Room/hall name to surface on a long-press, or `nil` when the
    /// scraper left it blank (e.g. Apollo, Rialto) or it's only
    /// whitespace — so a blank value never pops an empty tooltip.
    var displayRoom: String? {
        guard let room = room?.trimmingCharacters(in: .whitespacesAndNewlines),
              !room.isEmpty else { return nil }
        return room
    }
}

/// Canonical public URL for a film's `/{city}/movie/{slug}` page — the iOS
/// counterpart of the server's `controllers.FilmHref`. Backs the Share
/// button on `FilmDetailView` and the long-press "Skopiuj link" on
/// `FilmCardView`, so a link shared from the app is byte-identical to one
/// copied off the website.
///
/// The slug is whatever `/api/repertoire` served for the film — deliberately
/// NOT recomputed here. The server's fold covers Polish and German diacritics,
/// ß, and Cyrillic; a Swift reimplementation would be a second copy of those
/// rules, free to drift into links that 404. When it's absent (an older
/// server), the legacy `?title=` form is emitted instead; the server still
/// answers that form and 301s it onto the slug.
///
/// The origin is PASSED IN rather than hardcoded. It used to be the Polish
/// host, which made every share from the UK, Germany, the US or Spain a dead
/// link: a Barcelona film went out as `kinowo.net/barcelona/movie/…`, which
/// 404s, because that city lives on `showtimes.cc/es`. Taking it as a parameter
/// also keeps this file inside `KinowoCore`, which excludes the Combine-only
/// `Auth` layer where `kinowoBaseURL` lives.
enum FilmShareLink {
    /// Allowed set for the `title` query value: the unreserved chars plus
    /// the `*-._` that Java's `URLEncoder.encode` also leaves literal.
    /// Everything else — space, `:`, `&`, `?`, diacritics — percent-encodes,
    /// matching `URLEncoder.encode(title).replace("+", "%20")` byte for byte.
    private static let titleAllowed: CharacterSet = {
        var set = CharacterSet()
        set.insert(charactersIn: "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789*-._")
        return set
    }()

    /// The canonical link for a film, given the slug `/api/repertoire` served
    /// for it. Both segments are already URL-safe (lowercase ASCII + hyphens),
    /// so nothing needs encoding.
    static func url(origin: URL, forSlug slug: String, citySlug: String) -> URL {
        origin.appendingPathComponent(citySlug).appendingPathComponent("movie").appendingPathComponent(slug)
    }

    /// The film's link, preferring its canonical slug address and falling back
    /// to the legacy query form for a film the server didn't send a slug for.
    static func url(origin: URL, for film: Film, citySlug: String) -> URL {
        if let slug = film.slug, !slug.isEmpty {
            return url(origin: origin, forSlug: slug, citySlug: citySlug)
        }
        return url(origin: origin, forTitle: film.title, citySlug: citySlug)
    }

    /// The pre-slug form. The film page is city-scoped, so the link must carry
    /// the slug of the city the sharer is browsing — a city-less
    /// `/movie?title=…` has no server route and 404s. `citySlug` is already
    /// URL-safe, so only the title needs encoding.
    static func url(origin: URL, forTitle title: String, citySlug: String) -> URL {
        let encoded = title.addingPercentEncoding(withAllowedCharacters: titleAllowed) ?? title
        // `encoded` and `citySlug` contain only URL-safe characters, so this parses; were it not to, the
        // deployment's own page is what is shared.
        return URL(string: "\(origin.absoluteString)/\(citySlug)/movie?title=\(encoded)") ?? origin
    }
}

/// A URL the server emits that Foundation may refuse — decoded to `nil` rather
/// than failing the whole payload.
///
/// A poster URL is copied verbatim from whatever CDN a cinema publishes, and
/// one of them carrying a space or a bare non-ASCII character is enough for
/// `URL(string:)` to throw inside a synthesized `Decodable`, which throws away
/// every film in the listing for the sake of one poster. The fixture-server
/// contract test found exactly that at index 14 of Poznań's repertoire. A poster
/// is decoration; the film and its showings are the content, so the URL is
/// parsed leniently — percent-encoding what Foundation cannot swallow — and
/// given up as `nil` when even that fails.
@propertyWrapper
struct LenientURL: Codable, Hashable {
    var wrappedValue: URL?

    init(wrappedValue: URL?) { self.wrappedValue = wrappedValue }

    init(from decoder: Decoder) throws {
        let container = try decoder.singleValueContainer()
        if container.decodeNil() { wrappedValue = nil; return }
        wrappedValue = LenientURL.parse(try container.decode(String.self))
    }

    func encode(to encoder: Encoder) throws {
        var container = encoder.singleValueContainer()
        if let url = wrappedValue { try container.encode(url.absoluteString) } else { try container.encodeNil() }
    }

    /// `URL(string:)`, then the same string with the characters Foundation
    /// refuses percent-encoded, then nothing.
    static func parse(_ raw: String) -> URL? {
        let trimmed = raw.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !trimmed.isEmpty else { return nil }
        if let url = URL(string: trimmed) { return url }
        return trimmed.addingPercentEncoding(withAllowedCharacters: .urlQueryAllowed).flatMap(URL.init(string:))
    }
}

/// A list of URLs decoded the same way, dropping the entries that cannot be
/// parsed instead of failing the list.
@propertyWrapper
struct LenientURLs: Codable, Hashable {
    var wrappedValue: [URL]

    init(wrappedValue: [URL]) { self.wrappedValue = wrappedValue }

    init(from decoder: Decoder) throws {
        let container = try decoder.singleValueContainer()
        if container.decodeNil() { wrappedValue = []; return }
        wrappedValue = try container.decode([String].self).compactMap(LenientURL.parse)
    }

    func encode(to encoder: Encoder) throws {
        var container = encoder.singleValueContainer()
        try container.encode(wrappedValue.map(\.absoluteString))
    }
}

// A synthesized `Decodable` calls `decode`, not `decodeIfPresent`, for a wrapped
// property, so an absent key would throw before the wrapper ever ran. These make
// a missing key read as no URL / no URLs, as the plain `URL?` / `[URL]` fields
// they replace did.
extension KeyedDecodingContainer {
    func decode(_ type: LenientURL.Type, forKey key: Key) throws -> LenientURL {
        try decodeIfPresent(type, forKey: key) ?? LenientURL(wrappedValue: nil)
    }

    func decode(_ type: LenientURLs.Type, forKey key: Key) throws -> LenientURLs {
        try decodeIfPresent(type, forKey: key) ?? LenientURLs(wrappedValue: [])
    }
}
