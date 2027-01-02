import Foundation

extension TimeZone {
    /// The app's historical default zone — the default for the pruning and
    /// day-bucket helpers below, kept so every existing PL-only call site (and
    /// its tests) behaves exactly as before without passing a zone. UK/DE call
    /// sites thread the selected country's zone in explicitly.
    static let warsaw = TimeZone(identifier: "Europe/Warsaw") ?? .current
}

enum DateFilter: Hashable {
    case anytime
    case today
    case tomorrow
    case week
    case specific(String) // YYYY-MM-DD

    // Dated options first (today / tomorrow / this week), with the catch-all
    // "anytime" pushed to the rightmost slot so the bar reads as
    // "narrow → broad" left-to-right.
    //
    // The user-facing captions live in `DateFilter.label` over in
    // `Views/LocalizedCaptions.swift`: they read the string catalog, which is an
    // app-target resource `KinowoCore` deliberately doesn't ship.
    static let presets: [DateFilter] = [.today, .tomorrow, .week, .anytime]

    /// Whether a screening `dateString` falls in this filter's window, judged in
    /// `zone` — the selected country's local zone. "Today"/"tomorrow" are the
    /// calendar days in that zone, so near midnight a UK user sees the London
    /// day, not the Warsaw one.
    func matches(date dateString: String, now: Date, zone: TimeZone = .warsaw) -> Bool {
        switch self {
        case .anytime:
            return true
        case .today:
            return dateString == DateFilter.iso(now, zone: zone)
        case .tomorrow:
            return dateString == DateFilter.iso(now.addingTimeInterval(86_400), zone: zone)
        case .week:
            let today = DateFilter.iso(now, zone: zone)
            let in6   = DateFilter.iso(now.addingTimeInterval(6 * 86_400), zone: zone)
            return dateString >= today && dateString <= in6
        case .specific(let d):
            return dateString == d
        }
    }

    /// `now`'s calendar date (`yyyy-MM-dd`) in `zone`. Uses a local `Calendar`
    /// (a value type, so thread-safe) rather than a shared `DateFormatter`; the
    /// explicit Gregorian calendar + `%02d` formatting keep the output locale-
    /// and zone-independent apart from the day boundary `zone` defines.
    static func iso(_ date: Date, zone: TimeZone = .warsaw) -> String {
        var cal = Calendar(identifier: .gregorian)
        cal.timeZone = zone
        let c = cal.dateComponents([.year, .month, .day], from: date)
        return String(format: "%04d-%02d-%02d", c.year ?? 0, c.month ?? 0, c.day ?? 0)
    }
}

/// Mirrors the web's Filtry dropdown: per-axis format tokens (Wymiar /
/// Wersja / IMAX) combined with a from-hour lower bound. Each axis is
/// independent — empty strings on the radio axes (`dimension`, `language`)
/// mean "no constraint", and `fromHour < 0` means "Dowolna". A showtime
/// passes when EVERY non-empty constraint matches, matching
/// `applyFilters()` on the web side.
struct FormatFilter: Equatable {
    var dimension: String = ""    // "" | "2D" | "3D"
    var language: String = ""     // "" | one of the country's `VersionTokens` ("NAP" | "DUB" in Poland)
    var imax: Bool = false
    var fromHour: Int = -1        // -1 = Dowolna
    var fromMinute: Int = 0

    static let empty = FormatFilter()

    var isEmpty: Bool {
        dimension.isEmpty && language.isEmpty && !imax && fromHour < 0
    }

    /// Tokens that the badge's `data-format` set must contain. Empty
    /// list = no constraint from the format axes (the time axis can
    /// still narrow things).
    private var requiredTokens: [String] {
        var tokens: [String] = []
        if !dimension.isEmpty { tokens.append(dimension) }
        if !language.isEmpty  { tokens.append(language)  }
        if imax               { tokens.append("IMAX")    }
        return tokens
    }

    /// `nil` when the user picked "Dowolna" (any time).
    var fromMinutes: Int? {
        fromHour >= 0 ? fromHour * 60 + fromMinute : nil
    }

    /// This filter minus any axis `films` can't satisfy: an IMAX pick carried
    /// into a city with no IMAX showtime (a city switch, a deep link) would
    /// blank the list while the sheet — which hides the toggle there — offers
    /// no way to undo it. Kept, not cleared, so it applies again back in an
    /// IMAX city. Mirrors the web, whose checkbox isn't rendered at all there.
    func applicable(to films: [Film]) -> FormatFilter {
        guard imax && !films.hasImaxShowtime else { return self }
        var f = self
        f.imax = false
        return f
    }

    /// `impliedVersion` is the country's version of a slot naming none
    /// (`FilmTagPills.impliedVersions`: Poland's NAP), and a slot naming no
    /// dimension is 2D — read as the film screen's tag pills read it.
    func matches(showtime: Showtime, impliedVersion: String?) -> Bool {
        let tokens = requiredTokens
        if !tokens.isEmpty {
            let badge = FilmTagPills.slotTokens(showtime.format, impliedVersion: impliedVersion)
            for t in tokens where !badge.contains(t) { return false }
        }
        if let from = fromMinutes {
            let parts = showtime.time.split(separator: ":").compactMap { Int($0) }
            // Unparseable time → never filtered out (matches the web's
            // `timeMin < 0 || timeMin >= fromMin` guard).
            if parts.count == 2 && (parts[0] * 60 + parts[1]) < from {
                return false
            }
        }
        return true
    }
}

/// Mirrors the web's `#sort-by` dropdown (`js/shared/filters.js` `compareCards`).
/// `earliest` puts the soonest remaining screening first (the default);
/// `rating` orders by weighted rating, descending. Both are offered in the
/// iOS Filtry sheet.
/// The user-facing captions live in `SortOption.label` over in
/// `Views/LocalizedCaptions.swift`, alongside `DateFilter`'s — see the note there.
enum SortOption: String, CaseIterable, Hashable {
    case earliest
    case rating
}

extension Sequence where Element == Film {
    /// Apply the chosen sort. `.earliest` orders by each film's soonest
    /// remaining screening; `.rating` orders by weighted rating descending.
    /// Both tie-break to the earliest showing and then to input order —
    /// exactly the web's `compareCards` (`js/shared/filters.js`) and Android's
    /// `sortedFor`.
    ///
    /// The key has to be recomputed here rather than trusted from the payload:
    /// the server sorts once by each film's earliest showtime across the WHOLE
    /// schedule, but the listing shows a `filteredFor` copy narrowed to one day
    /// and the enabled cinemas/formats. On the Tomorrow page, or with a
    /// from-hour set, a film's soonest VISIBLE slot is not the one the server
    /// ranked it by — which is why keeping the incoming order put the cards in
    /// the wrong sequence everywhere except the current day.
    ///
    /// Swift's `sorted` is not stable, so the input offset is carried through
    /// as the final tie-break rather than assumed.
    func sorted(by option: SortOption) -> [Film] {
        enumerated()
            .map { (offset: $0.offset, film: $0.element, earliest: $0.element.earliestShowing) }
            .sorted { lhs, rhs in
                if option == .rating {
                    let a = lhs.film.ratings.weightedRating
                    let b = rhs.film.ratings.weightedRating
                    if a != b { return a > b }
                }
                if lhs.earliest != rhs.earliest { return lhs.earliest < rhs.earliest }
                return lhs.offset < rhs.offset
            }
            .map(\.film)
    }

    /// Drop screenings already in the past and re-sort cinemas by the
    /// earliest remaining slot of the day. Mirrors the web's
    /// `MovieController.toSchedules`:
    /// - showtimes with `dateTime <= now - 30min` are dropped (a
    ///   screening that started 25 min ago still counts as future);
    /// - within each day, cinemas are ordered by their earliest
    ///   remaining showtime that day;
    /// - cinema-groups / days / films that empty out are removed.
    ///
    /// The server applies the same logic at request time, but `RepertoireStore`
    /// re-applies it locally on every path that updates `films` — on-foreground,
    /// a freshly-decoded reload, and a 304's replayed cache entry alike —
    /// since any of those can be older than the caller's own clock by the time
    /// they're applied (a slow round trip, a cache entry that predates the
    /// cutoff). That keeps the cutoff correct as wall-clock advances even when
    /// the payload itself hasn't changed.
    func prunedPastShowings(now: Date, zone: TimeZone = .warsaw) -> [Film] {
        compactMap { film in
            let days: [DayShowings] = film.showings.compactMap { day in
                let kept: [CinemaShowings] = day.cinemas.compactMap { cg in
                    cg.keeping { ShowtimeClock.isFuture($0, on: day.date, now: now, zone: zone) }
                }
                guard !kept.isEmpty else { return nil }
                let sorted = kept.sorted {
                    ShowtimeClock.earliestMinutes($0) < ShowtimeClock.earliestMinutes($1)
                }
                return DayShowings(date: day.date, label: day.label, cinemas: sorted)
            }
            return film.narrowed(to: days)
        }
    }

    /// Does any showtime, on any loaded day, screen in IMAX? The Filtry sheet
    /// offers "IMAX only" just then — the web's `hasImaxShowtime` twin.
    var hasImaxShowtime: Bool {
        contains { film in
            film.showings.contains { day in
                day.cinemas.contains { cg in
                    cg.showtimes.contains { $0.format.split(separator: " ").contains("IMAX") }
                }
            }
        }
    }

    /// Apply the cross-screen filter stack — date / format / search /
    /// hidden / excluded cinemas — to a list of films.
    ///
    /// `disabledCinemas` is the one cinema axis: an EXCLUSION set, exactly like
    /// the web's `disabledCinemas`. Any cinema-group whose name is in the set is
    /// dropped; empty = every cinema shown. Both city shapes use it — a flat
    /// city ticks cinemas off one by one in the Filtry sheet, a split city (e.g.
    /// London) by area — and it is global across cities, so a stale name from
    /// another city simply never matches.
    ///
    /// Semantics otherwise mirror the web's `applyFilters()`: drop a showtime
    /// whose format/time-from doesn't pass, drop a cinema-group whose
    /// every showtime fell out, drop a day whose every cinema-group
    /// fell out, drop a film whose every day fell out. A film stays
    /// visible as long as one badge somewhere still passes.
    func filteredFor(
        _ picks: ListingPicks,
        format: FormatFilter = .empty,
        excluding excluded: ExcludedAxes = ExcludedAxes(),
        at moment: ListingMoment
    ) -> [Film] {
        let trimmedQuery = picks.query.trimmingCharacters(in: .whitespacesAndNewlines).lowercased()
        return compactMap { film in
            if picks.hidden.contains(film.title) { return nil }
            if !trimmedQuery.isEmpty && !film.matchesSearch(trimmedQuery) { return nil }
            if excluded.rules(out: film) { return nil }
            let days: [DayShowings] = film.showings.compactMap { day in
                if !picks.date.matches(date: day.date, now: moment.now, zone: moment.zone) { return nil }
                let cinemas: [CinemaShowings] = day.cinemas.compactMap { cg in
                    if picks.disabledCinemas.contains(cg.cinema) { return nil }
                    return cg.keeping { format.isEmpty || format.matches(showtime: $0, impliedVersion: moment.impliedVersion) }
                }
                guard !cinemas.isEmpty else { return nil }
                return DayShowings(date: day.date, label: day.label, cinemas: cinemas)
            }
            return film.narrowed(to: days)
        }
    }

    /// Resolve the complete, all-days film for a listing film handed to the
    /// detail screen. The day-paged grids navigate with a `filteredFor`
    /// copy whose `showings` were pruned to the tapped day-page; the detail
    /// screen is a full-schedule view, so it re-resolves the whole film by
    /// title from this (unfiltered) `store.films` list — the same lookup the
    /// deep-link push and Android's `films.firstOrNull { it.title == title }`
    /// already do. Falls back to `film` itself when the title is no longer in
    /// the listing (it just left the repertoire).
    func fullFilm(for film: Film) -> Film {
        first { $0.title == film.title } ?? film
    }

    /// Every cinema named anywhere in this film list, de-duplicated and
    /// ordered by its short pill label. Fed the whole loaded repertoire it is
    /// the city's cinema set — which is what drives the cinema pill row and the
    /// `?cinema=` deep link's web-compat write.
    func allCinemas() -> [String] {
        var seen = Set<String>()
        var out: [String] = []
        for film in self {
            for day in film.showings {
                for cinema in day.cinemas where seen.insert(cinema.cinema).inserted {
                    out.append(cinema.cinema)
                }
            }
        }
        return out.sorted { CinemaSection.pillName(for: $0) < CinemaSection.pillName(for: $1) }
    }

    /// Pivot the (cross-cinema) film list into per-cinema sections. The
    /// web's `/kina` controller emits this shape directly from
    /// `CinemaSchedule`; iOS only sees the per-film grouping from `/`,
    /// so the same view shape is rebuilt here. Each output `Film`
    /// carries only the showings that happen at the section's cinema —
    /// so dropping the per-card cinema label (`showCinemaHeaders=false`)
    /// is non-lossy.
    ///
    /// Sections are ordered alphabetically by cinema name to match the
    /// Kina-tab pill row; films inside a section keep the input order
    /// (which is the global "earliest showtime" ordering coming from
    /// the server's `/` HTML).
    func groupedByCinema() -> [CinemaSection] {
        var perCinema: [String: [Film]] = [:]
        for film in self {
            for (cinema, narrowed) in film.narrowedPerCinema() {
                perCinema[cinema, default: []].append(narrowed)
            }
        }
        return perCinema.sorted { CinemaSection.pillName(for: $0.key) < CinemaSection.pillName(for: $1.key) }.map {
            CinemaSection(cinema: $0.key, films: $0.value)
        }
    }
}

/// What narrows a listing apart from the Filtry sheet's session axes: the day page, the search box and the
/// persisted picks (hidden films, unticked cinemas).
struct ListingPicks {
    var date: DateFilter = .anytime
    var query = ""
    var hidden: Set<String> = []
    var disabledCinemas: Set<String> = []
}

/// When and where a listing is read: the clock, the city's zone and the country's version of a slot naming
/// none (`FilmTagPills.impliedVersions`: Poland's NAP).
struct ListingMoment {
    var now: Date
    var zone: TimeZone = .warsaw
    var impliedVersion: String? = nil
}

/// The multi-value filter axes as EXCLUSION sets: a film is ruled out when every value it
/// carries on an axis is excluded. A film with no genre / director / cast listed is never ruled
/// out by that axis; one with no country is ruled out by any country exclusion (as the web does).
struct ExcludedAxes: Equatable {
    var countries: Set<String> = []
    var genres: Set<String> = []
    var directors: Set<String> = []
    var cast: Set<String> = []

    func rules(out film: Film) -> Bool {
        if !countries.isEmpty && Set(film.countries).isSubset(of: countries) { return true }
        return Self.allExcluded(film.genres, genres)
            || Self.allExcluded(film.directors, directors)
            || Self.allExcluded(film.cast, cast)
    }

    private static func allExcluded(_ values: [String], _ excluded: Set<String>) -> Bool {
        !excluded.isEmpty && !values.isEmpty && Set(values).isSubset(of: excluded)
    }
}

/// Combines a screening's `YYYY-MM-DD` date and `HH:MM` time into a
/// wall-clock moment in the cinema's local zone — Europe/Warsaw for a
/// Polish city, Europe/London for a UK one — matching the zone the web
/// prunes against (`City.zoneId`). Pulled out so `prunedPastShowings`
/// and any future caller (detail screen, notifications) share one
/// implementation of "is this slot still in the future" and "what minute
/// does this cinema's earliest slot start".
enum ShowtimeClock {

    /// Match the web's `isAfter(now.minusMinutes(30))` — a slot is
    /// "future" if its wall-clock dateTime (read in `zone`) is strictly
    /// after `now - 30min`. A screening that started 25 min ago is still
    /// considered live; one that started 31 min ago is dropped. Slots
    /// whose `time` doesn't parse are kept (don't silently drop badges
    /// we can't reason about — same defensive stance as
    /// `FormatFilter.matches`).
    static func isFuture(_ slot: Showtime, on date: String, now: Date, zone: TimeZone = .warsaw) -> Bool {
        guard let dt = wallClockDate(date: date, time: slot.time, zone: zone) else { return true }
        return dt > now.addingTimeInterval(-30 * 60)
    }

    /// Minute-of-day of the earliest slot in a cinema-group. Sentinel
    /// `Int.max` for an empty list so an unsortable input lands at the
    /// end rather than crashing — empty cinema-groups should have been
    /// dropped before calling this, so the sentinel exists purely to
    /// keep the comparator total.
    static func earliestMinutes(_ cg: CinemaShowings) -> Int {
        cg.showtimes
            .compactMap(minutesOfDay)
            .min() ?? Int.max
    }

    private static func minutesOfDay(_ slot: Showtime) -> Int? {
        let parts = slot.time.split(separator: ":").compactMap { Int($0) }
        guard parts.count == 2 else { return nil }
        return parts[0] * 60 + parts[1]
    }

    /// The instant of `date`+`time` read as wall-clock in `zone`. A local
    /// `Calendar` (value type → thread-safe, unlike a shared `DateFormatter`)
    /// with manual `Int` parsing; returns nil on a malformed date/time so the
    /// caller can keep an unparseable slot rather than mis-drop it.
    private static func wallClockDate(date: String, time: String, zone: TimeZone) -> Date? {
        let d = date.split(separator: "-").compactMap { Int($0) }
        let t = time.split(separator: ":").compactMap { Int($0) }
        guard d.count == 3, t.count == 2 else { return nil }
        var cal = Calendar(identifier: .gregorian)
        cal.timeZone = zone
        var comps = DateComponents()
        comps.year = d[0]; comps.month = d[1]; comps.day = d[2]
        comps.hour = t[0]; comps.minute = t[1]
        return cal.date(from: comps)
    }
}

private extension Film {
    /// This film once per cinema it plays at, narrowed to that cinema's showings.
    func narrowedPerCinema() -> [(cinema: String, film: Film)] {
        let cinemas = Set(showings.flatMap { $0.cinemas.map(\.cinema) })
        return cinemas.compactMap { cinema in
            let days: [DayShowings] = showings.compactMap { day in
                let kept = day.cinemas.filter { $0.cinema == cinema }
                return kept.isEmpty ? nil : DayShowings(date: day.date, label: day.label, cinemas: kept)
            }
            return narrowed(to: days).map { (cinema, $0) }
        }
    }
}
