import Foundation

/// Durable local persistence of the last fetched catalog — the raw
/// `{countries,cities}` body plus its ETag — in `UserDefaults`. So a relaunch
/// starts from the last fetch (not the bundled seed), and the first fetch
/// revalidates with the persisted ETag (a 304 when nothing changed).
///
/// `UserDefaults`-backed (not the caches directory) so the OS never evicts it
/// under storage pressure. The store injects a throwaway suite in tests to
/// round-trip without touching the real defaults.
struct CatalogCache {
    private let defaults: UserDefaults
    private let bodyKey = "catalogBody"
    private let etagKey = "catalogEtag"

    init(defaults: UserDefaults = .standard) {
        self.defaults = defaults
    }

    /// The persisted `(body, etag)`, or `nil` when nothing has been saved yet
    /// (a fresh install, before the first successful fetch).
    func load() -> (body: String, etag: String?)? {
        guard let body = defaults.string(forKey: bodyKey) else { return nil }
        return (body, defaults.string(forKey: etagKey))
    }

    /// Persist the freshly-fetched body + its ETag, overwriting the prior one.
    func save(body: String, etag: String?) {
        defaults.set(body, forKey: bodyKey)
        defaults.set(etag, forKey: etagKey)
    }

    /// The bytes of the `catalog-seed.json` bundled in `bundle` (the build's catalog, shipped in the
    /// distro), or nil when there is no bundle or no such resource. The store decodes them.
    func loadSeed(from bundle: Bundle?) -> Data? {
        guard let url = bundle?.url(forResource: "catalog-seed", withExtension: "json") else { return nil }
        return LoggedFiles.contents(of: url)
    }

    /// Drop the persisted fetch, so the next `CatalogStore.init()` falls back
    /// to the bundled seed. UI-test-only (see `KINOWO_CLEAR_CATALOG_CACHE`): a
    /// prior interactive/test session's live fetch otherwise wins over the
    /// seed indefinitely, since nothing else ever clears this key.
    func clear() {
        defaults.removeObject(forKey: bodyKey)
        defaults.removeObject(forKey: etagKey)
    }

    #if DEBUG
    /// Clears the persisted fetch when the launch asks for it (`KINOWO_CLEAR_CATALOG_CACHE`): UI tests that
    /// assert on the BUNDLED seed's shape need it deterministically — a prior run's live fetch otherwise
    /// persists indefinitely and silently wins over a freshly-updated seed.
    func clearForUITests(_ launch: LaunchEnvironment) {
        if launch.isSet("KINOWO_CLEAR_CATALOG_CACHE") { clear() }
    }
    #else
    /// Release builds read no UI-test hook.
    func clearForUITests(_ launch: LaunchEnvironment) {}
    #endif
}
