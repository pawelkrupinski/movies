import Foundation
import KinowoTestSupport
@testable import KinowoCore

/// Test-only helpers: a scratch directory per test, and seeding an entry.
///
/// Seed a cache entry from a model value, through the production save: encoded
/// here, on the test's thread, as the server would have sent it, and on disk
/// when this returns — so a store built next, over its own cache instance of
/// the same file (the queue orders only one instance's accesses), reads it. Production has
/// no such call — `ConditionalListEndpoint` saves the response's own bytes — so
/// it lives with the tests. (KinowoNetworkingTests carries the same helper: the
/// two targets share no support module on Linux, where this one also builds.)
extension ConditionalPayloadCache {
    func save(_ payload: [Payload], deployment: URL, city: String, lastModified: String?) {
        guard let body = try? JSONEncoder().encode(payload) else { return }
        saveInBackground(body: body, deployment: deployment, city: city, lastModified: lastModified)
        queue.sync {}
    }
}

extension ConditionalPayloadCache {
    /// A fresh, empty directory of one test's own for its caches, under the
    /// temp directory — never the user's caches (`defaultDirectory`), which a
    /// concurrent `swift test` and the developer's own app share by file name.
    /// Remove it with `discardScratchDirectory(_:)` in `tearDown`.
    /// Gone at process exit even when no `tearDown` runs (`ScratchDirectory`).
    static func scratchDirectory() -> URL {
        ScratchDirectory.make("ConditionalPayloadCache")
    }

    static func discardScratchDirectory(_ directory: URL) {
        ScratchDirectory.discard(directory)
    }
}

extension ConditionalPayloadCache {
    /// Where an entry is keyed: the deployment and the city slug.
    typealias Place = (deployment: URL, city: String)

    /// The `Last-Modified` a read at `read` is handed after an empty payload was
    /// saved at `saved` stamped `stamp`.
    func lastModified(at read: Place, afterSaving saved: Place, stampedAs stamp: String) async -> String? {
        save([], deployment: saved.deployment, city: saved.city, lastModified: stamp)
        return await lastModified(deployment: read.deployment, city: read.city)
    }
}
