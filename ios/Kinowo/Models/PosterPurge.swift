import Foundation

/// The daily purge of cached posters: which posters are worth keeping, and whether today is a day to purge.
enum PosterPurge {
    /// The poster URLs to keep, or nil when nothing should be purged today: an empty listing (a failed cold
    /// load with no network and no disk cache must not wipe the whole poster cache) or a purge already
    /// done today (`lastPurgeDay`, `UserPreferences.posterPurgeDay`). `films` is already pruned to those
    /// with a future showing, so their poster and fallback URLs are exactly the set worth keeping.
    static func keepURLs(films: [Film], lastPurgeDay: String?, today: String) -> [URL]? {
        guard !films.isEmpty, lastPurgeDay != today else { return nil }
        return films.flatMap { film -> [URL] in (film.posterURL.map { [$0] } ?? []) + film.fallbackPosterURLs }
    }
}

extension Array {
    /// `self`, or `cached` when `self` is empty — asked only then, it is a disk read (a warm start fills an
    /// empty listing from the cache, never replaces one already showing).
    func filledIfEmpty(from cached: @autoclosure () -> [Element]?) -> [Element] {
        isEmpty ? (cached() ?? self) : self
    }
}
