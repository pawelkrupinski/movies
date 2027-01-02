import Foundation

/// The caches' file reads, writes and removals, each failure logged (`AppLog`) instead of dropped.
enum LoggedFiles {
    /// The bytes of the file at `url`; nil for one that is not there (no failure), and for one that cannot be
    /// read (logged).
    static func contents(of url: URL) -> Data? {
        guard FileManager.default.fileExists(atPath: url.path) else { return nil }
        return AppLog.attempt("reading \(url.lastPathComponent)") { try Data(contentsOf: url) }
    }

    /// Writes `data` atomically to `url`; a failed write is an error.
    static func save(_ data: Data, to url: URL) {
        do { try data.write(to: url, options: .atomic) } catch {
            AppLog.failure("writing \(url.lastPathComponent)", error, at: .error)
        }
    }

    /// Removes the file at `url`, if there is one.
    static func remove(_ url: URL) {
        guard FileManager.default.fileExists(atPath: url.path) else { return }
        AppLog.attempt("removing \(url.lastPathComponent)") { try FileManager.default.removeItem(at: url) }
    }
}
