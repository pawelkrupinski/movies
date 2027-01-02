import Foundation
#if canImport(FoundationNetworking)
import FoundationNetworking
#endif

/// Dotted numeric version comparison — the Swift mirror of Scala
/// `models.ClientVersion` (web/src/main/scala/models/ClientSupport.scala),
/// which is the reference this and the Android gate are written against.
enum ClientVersion {

    /// `"1.2.3"` → `[1, 2, 3]`; nil for anything non-numeric. Trailing parts are
    /// optional, so `"1.0"` and `"1.0.0"` both parse and compare equal.
    static func parse(_ version: String) -> [Int]? {
        let parts = version.trimmingCharacters(in: .whitespaces)
            .split(separator: ".", omittingEmptySubsequences: false)
        guard !parts.isEmpty,
              parts.allSatisfy({ !$0.isEmpty && $0.allSatisfy { $0.isASCII && $0.isNumber } })
        else { return nil }
        let numbers = parts.compactMap { Int($0) }   // drops only an Int-overflowing part
        return numbers.count == parts.count ? numbers : nil
    }

    /// What a version says against a minimum: at least it, below it, or one of them doesn't parse.
    enum Comparison { case atLeast, below, unparseable }

    /// `.atLeast` when `version` is at least `minimum`, compared component-wise with
    /// missing components read as 0 (so 1.10 > 1.9 and 1.0 == 1.0.0); `.unparseable`
    /// when either side doesn't parse.
    static func isAtLeast(_ version: String, minimum: String) -> Comparison {
        guard let v = parse(version), let m = parse(minimum) else { return .unparseable }
        let width = max(v.count, m.count)
        let pad = { (s: [Int]) in s + Array(repeating: 0, count: width - s.count) }
        return (zip(pad(v), pad(m)).first { $0 != $1 }.map { $0 > $1 } ?? true) ? .atLeast : .below
    }
}

/// The `GET /api/client-support` body: `{"android":{…},"ios":{…}}`. Only the
/// `ios` half is read here; `android` is ignored so its shape can't break us.
struct ClientSupport: Decodable, Equatable {
    let ios: Platform

    /// One platform's rule — GATED only when both halves are present (a minimum
    /// with nowhere to send people would strand them in a dead app).
    struct Platform: Decodable, Equatable {
        let minimumVersion: String?
        let storeUrl: String?

        var isGated: Bool { minimumVersion != nil && storeUrl != nil }

        /// Unsupported ONLY when gated AND `version` parses AND it is below the
        /// minimum; an unparseable version (either side) counts as supported —
        /// locking someone out of a working app is the worse failure.
        func isSupported(version: String) -> Bool {
            guard isGated, let minimum = minimumVersion else { return true }
            return ClientVersion.isAtLeast(version, minimum: minimum) != .below
        }

        /// Where to send a client on `version`: the store URL when it must
        /// update, nil when it may keep using the app.
        func updateURL(forVersion version: String) -> URL? {
            guard !isSupported(version: version), let storeUrl else { return nil }
            return URL(string: storeUrl)
        }
    }

    static func decode(_ data: Data) throws -> ClientSupport {
        try JSONDecoder().decode(ClientSupport.self, from: data)
    }

    /// Where to send a build on `appVersion`, from what the server answered: only a 2xx whose body decodes
    /// and gates this build says anything. Anything else — a non-HTTP answer, an error status, a body that
    /// doesn't decode (thrown, for the caller to report) — names no update, so an outage of ours never locks anyone out.
    static func requiredUpdate(data: Data, response: URLResponse, appVersion: String) throws -> URL? {
        guard let http = response as? HTTPURLResponse, (200..<300).contains(http.statusCode) else { return nil }
        return try decode(data).ios.updateURL(forVersion: appVersion)
    }
}
