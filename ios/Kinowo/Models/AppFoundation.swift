import Foundation
#if canImport(os)
import os
#endif

/// Where a failure the app carries on from is said: the system log (stderr on Linux), so it is seen rather
/// than dropped.
enum AppLog {
    /// `warning`: handled by policy (offline, a cache read that fails). `error`: someone must act (content that
    /// does not decode, a failed write, a failed sign-in).
    enum Severity: Equatable { case warning, error }

    /// How loud `error` is, nil when it is no failure at all (a cancellation).
    static func severity(of error: Error) -> Severity? {
        if error is CancellationError || (error as? URLError)?.code == .cancelled { return nil }
        if error is DecodingError || error is EncodingError { return .error }
        return .warning
    }

    /// Logs that `what` failed with `error`, at `level` or else at the error's own `severity`.
    static func failure(_ what: String, _ error: Error, at level: Severity? = nil) {
        guard let severity = severity(of: error) else { return }
        write("\(what) failed: \(error)", at: level ?? severity)
    }

    /// `body`'s value, or nil with the failure logged.
    static func attempt<Value>(_ what: String, _ body: () throws -> Value) -> Value? {
        do { return try body() } catch {
            failure(what, error)
            return nil
        }
    }

    /// `attempt` for a `body` that suspends, run where the caller is.
    static func attempt<Value>(_ what: String, isolation: isolated (any Actor)? = #isolation,
                               _ body: () async throws -> Value) async -> Value? {
        do { return try await body() } catch {
            failure(what, error)
            return nil
        }
    }

    /// The bytes of the file at `url`; nil for one that is not there (no failure), and for one that cannot be
    /// read (logged).
    static func contents(of url: URL) -> Data? {
        guard FileManager.default.fileExists(atPath: url.path) else { return nil }
        return attempt("reading \(url.lastPathComponent)") { try Data(contentsOf: url) }
    }

    /// Writes `data` atomically to `url`; a failed write is an error.
    static func save(_ data: Data, to url: URL) {
        do { try data.write(to: url, options: .atomic) } catch {
            failure("writing \(url.lastPathComponent)", error, at: .error)
        }
    }

    /// Removes the file at `url`, if there is one.
    static func remove(_ url: URL) {
        guard FileManager.default.fileExists(atPath: url.path) else { return }
        attempt("removing \(url.lastPathComponent)") { try FileManager.default.removeItem(at: url) }
    }

    private static func write(_ message: String, at severity: Severity) {
        #if canImport(os)
        let log = Logger(subsystem: "dev.kinowo.Kinowo", category: "failure")
        switch severity {
        case .warning: log.warning("\(message, privacy: .public)")
        case .error: log.error("\(message, privacy: .public)")
        }
        #else
        FileHandle.standardError.write(Data("\(severity): \(message)\n".utf8))
        #endif
    }
}

extension URL {
    /// A URL written in the source. One that does not parse is a typo no run survives: the only trap.
    init(literal: StaticString) {
        guard let url = URL(string: "\(literal)") else { preconditionFailure("not a URL: \(literal)") }
        self = url
    }
}
