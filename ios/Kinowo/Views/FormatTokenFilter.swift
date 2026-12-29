import Foundation

/// Which of a card's showtime-format tokens a pill may drop.
///
/// A pill repeating what every showtime on the card shares reads as noise and
/// costs width the two-per-row layout does not have: six pills all saying `2D`
/// tell you nothing, and neither do six all saying `NAP` when the film screens
/// no other way. What survives is what actually separates one slot from the
/// next.
///
/// The comparison spans the WHOLE card — every cinema, every day — because that
/// is the span a reader compares across. A film Multikino screens dubbed and
/// Helios subtitled is mixed even though neither cinema is, and both keep their
/// tag; a film that is dubbed everywhere shows bare times. On the Kina tab each
/// card already holds one cinema, so the same rule reads as per-cinema there.
/// Same rule as the web's `FilmFormat` and Android's `FormatTokenFilter`.
///
/// Lives here rather than in `ShowingsView` because SwiftUI files are excluded
/// from the `swift test` target — the rule is testable here and would not be
/// there.
enum FormatTokenFilter {

    /// The tokens that say a slot's dimension. IMAX, 4DX, ScreenX and the rest
    /// are projection systems the vocabulary pairs with either (`IMAX 3D`,
    /// `4DE 3D`), not dimensions of their own.
    static let dimensionTokens: Set<String> = ["2D", "3D"]

    /// The dimension of a slot that names none.
    static let impliedDimension = "2D"

    /// What a pill on this card may drop: the tokens EVERY showtime across
    /// `days` carries, whatever they name, each read by
    /// `FilmTagPills.slotTokens`: one naming no dimension counts as
    /// `impliedDimension` (Kino Rialto writes `DUB` where Helios writes
    /// `2D DUB`), one naming no version as the country's `impliedVersion`
    /// (Multikino tags only its dubbed slots, so its `2D` is Cinema City's
    /// `2D NAP`); a format-less one sits out. Held to the vectors the
    /// web and Android read too, `test/resources/format-token-strip.json`.
    static func tokensToStrip(_ days: [DayShowings], impliedVersion: String?) -> Set<String> {
        let tokenSets = days
            .flatMap(\.cinemas)
            .flatMap(\.showtimes)
            .map(\.format)
            .filter { !$0.split(separator: " ").isEmpty }
            .map { FilmTagPills.slotTokens($0, impliedVersion: impliedVersion) }
        guard let first = tokenSets.first else { return [] }
        return tokenSets.dropFirst().reduce(first) { $0.intersection($1) }
    }

    static func filter(_ format: String, removing common: Set<String>) -> String {
        guard !common.isEmpty else { return format }
        return format.split(separator: " ")
            .filter { !common.contains(String($0)) }
            .joined(separator: " ")
    }
}

/// The film detail screen's tag pills: a row per kind of showtime token —
/// dimension, language version, screen format, accessibility — that the
/// film's showtimes actually VARY in (the owner, 2026-12-22: "only show
/// options if showtimes on the page actually vary in values of that tag").
/// Tapping pills narrows the showings to the slots carrying them: OR within a
/// kind, AND across kinds. Same rule as the web's `FilmTagPills` and Android's
/// `FilmTagPills`, held to `test/resources/format-tag-pills.json`.
enum FilmTagPills {

    /// What a token says about its screening. Declared in the order the rows show.
    enum Kind: String, CaseIterable {
        case dimension, version, screen, access
    }

    struct Row: Equatable {
        let kind: Kind
        /// Every token of `kind` the showtimes carry, sorted.
        let tokens: [String]
    }

    /// The screen formats of the server's vocabulary (`ScreeningTokens`).
    static let screenTokens: Set<String> = [
        "IMAX", "4DX", "4DE", "4D", "SCREENX", "ICE", "ISENSE", "PLF", "EPIC", "INFINITY", "DBOX",
        "LASER", "HDR", "HFR", "ATMOS", "DOLBY", "4K", "70MM", "35MM", "16MM", "VIP", "PREMIUM",
    ]

    /// The per-screening accessibility features of the vocabulary.
    static let accessTokens: Set<String> = ["AD", "OC"]

    /// Anything not a dimension, screen format or accessibility feature is a
    /// language version (NAP, DUB, VOSE, OmU, a language's own name).
    static func kind(of token: String) -> Kind {
        if FormatTokenFilter.dimensionTokens.contains(token) { return .dimension }
        if screenTokens.contains(token) { return .screen }
        if accessTokens.contains(token) { return .access }
        return .version
    }

    /// The language version a slot naming none is taken to be, by country code:
    /// Poland's NAP (Multikino tags only its dubbed slots). An unmarked slot in
    /// the UK or the US is the original version, so nothing is implied there.
    static let impliedVersions: [String: String] = ["pl": "NAP"]

    /// A slot's tokens as everything comparing slots reads them — the tag pills,
    /// the Filtry format axes and `FormatTokenFilter.tokensToStrip` alike: one
    /// naming no dimension (a token-less one too) is the implied 2D, and one
    /// naming no language version is `impliedVersion` where the country has one.
    static func slotTokens(_ format: String, impliedVersion: String?) -> Set<String> {
        var tokens = Set(format.split(separator: " ").map(String.init))
        if tokens.isDisjoint(with: FormatTokenFilter.dimensionTokens) { tokens.insert(FormatTokenFilter.impliedDimension) }
        if let impliedVersion, !tokens.contains(where: { kind(of: $0) == .version }) { tokens.insert(impliedVersion) }
        return tokens
    }

    /// The rows for slots of these `formats`: a kind is offered when the slots'
    /// tokens of it differ (carrying none of it is a value too), each slot read
    /// by `slotTokens`; a token-less slot sits out of the variation.
    static func rows(formats: [String], impliedVersion: String?) -> [Row] {
        let slots = formats.filter { !$0.split(separator: " ").isEmpty }
            .map { slotTokens($0, impliedVersion: impliedVersion) }
        return Kind.allCases.compactMap { rowKind in
            let ofKind = slots.map { $0.filter { Self.kind(of: $0) == rowKind } }
            guard Set(ofKind).count > 1 else { return nil }
            return Row(kind: rowKind, tokens: ofKind.reduce(Set<String>()) { $0.union($1) }.sorted())
        }
    }

    static func rows(_ days: [DayShowings], impliedVersion: String?) -> [Row] {
        rows(formats: days.flatMap(\.cinemas).flatMap(\.showtimes).map(\.format), impliedVersion: impliedVersion)
    }

    /// Whether a slot of `format` shows under `selected`: it carries one selected
    /// token of every kind that has one selected. Nothing selected shows everything.
    static func shows(_ format: String, selected: Set<String>, impliedVersion: String?) -> Bool {
        let tokens = slotTokens(format, impliedVersion: impliedVersion)
        return Dictionary(grouping: selected, by: kind(of:)).values
            .allSatisfy { !tokens.isDisjoint(with: $0) }
    }

    /// `days` with only the slots `selected` shows; a cinema or day left with none goes.
    static func filtered(_ days: [DayShowings], selected: Set<String>, impliedVersion: String?) -> [DayShowings] {
        guard !selected.isEmpty else { return days }
        return days.compactMap { day in
            let cinemas = day.cinemas.compactMap {
                $0.keeping { shows($0.format, selected: selected, impliedVersion: impliedVersion) }
            }
            return cinemas.isEmpty ? nil : DayShowings(date: day.date, label: day.label, cinemas: cinemas)
        }
    }
}
