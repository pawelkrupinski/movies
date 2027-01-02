import Foundation
#if canImport(KinowoCore)
@testable import KinowoCore
#endif

/// The live country + city catalog the app runs off, as one value: its countries and cities, the server's
/// old-owner and genre tables, and the ETag it was fetched under. `CatalogStore` holds the current one;
/// every decision about which one to hold — where a launch starts, what a fetch's answer means — is here,
/// pure over what was read, so it is tested as values.
struct CatalogSnapshot {
    let countries: [Country]
    let cities: [City]
    let bareSlugOwners: [String: String]
    let genreSpellings: GenreSpellings
    let etag: String?

    /// The compile-time registry: what a launch runs on with neither a persisted fetch nor a readable seed
    /// (should never be needed).
    static let fallback = CatalogSnapshot(countries: Country.all, cities: City.all, bareSlugOwners: [:],
                                          genreSpellings: GenreSpellings(), etag: nil)

    private init(countries: [Country], cities: [City], bareSlugOwners: [String: String], genreSpellings: GenreSpellings,
                 etag: String?) {
        self.countries = countries
        self.cities = cities
        self.bareSlugOwners = bareSlugOwners
        self.genreSpellings = genreSpellings
        self.etag = etag
    }

    private init(_ resolved: CatalogBody.Resolved, etag: String?) {
        self.init(countries: resolved.countries, cities: resolved.cities, bareSlugOwners: resolved.bareSlugOwners,
                  genreSpellings: resolved.genreSpellings, etag: etag)
    }

    /// Where a launch starts: the last persisted fetch if it decodes, else the bundled seed's bytes (asked
    /// only then: it is a file read) if they decode, else `fallback`.
    static func launch(persisted: (body: String, etag: String?)?, seed: @autoclosure () -> Data?) -> CatalogSnapshot {
        if let persisted, let parsed = CatalogBody.decode(persisted.body) { return CatalogSnapshot(parsed, etag: persisted.etag) }
        guard let data = seed(),
              let envelope = AppLog.attempt("catalog seed", { try JSONDecoder().decode(CatalogEnvelope.self, from: data) })
        else { return fallback }
        return CatalogSnapshot(envelope.catalog.resolved(), etag: envelope.etag)
    }

    /// `GET /api/catalog`, conditional on the ETag held.
    static func request(baseURL: URL, etag: String?) -> URLRequest {
        var request = URLRequest(url: baseURL.appendingPathComponent("api").appendingPathComponent("catalog"))
        request.setValue(KinowoUserAgent.value, forHTTPHeaderField: "User-Agent")
        request.cachePolicy = .reloadIgnoringLocalCacheData
        if let etag { request.setValue(etag, forHTTPHeaderField: "If-None-Match") }
        return request
    }

    /// What a fetch's answer does to the catalog held.
    enum Reply {
        /// 304: the held catalog is current.
        case unchanged
        /// A 2xx whose body decodes: the new catalog, and the body text to persist beside its ETag.
        case fresh(CatalogSnapshot, body: String)
        /// Anything else (offline, not HTTP, an error status, an undecodable body): keep what is held.
        case ignored
    }

    static func reply(_ attempt: Result<(Data, URLResponse), Error>) -> Reply {
        guard case .success((let data, let response)) = attempt, let http = response as? HTTPURLResponse else { return .ignored }
        if http.statusCode == 304 { return .unchanged }
        guard (200..<300).contains(http.statusCode),
              let body = String(data: data, encoding: .utf8), let parsed = CatalogBody.decode(body) else { return .ignored }
        return .fresh(CatalogSnapshot(parsed, etag: http.value(forHTTPHeaderField: "Etag")), body: body)
    }
}

/// The `/api/catalog` response body (and the `catalog` field of the bundled
/// seed): `{"countries":[…],"cities":[…],"bareSlugOwners":{…},"genres":{…}}`.
/// Countries arrive in the wire shape ([CountryDTO]) and are resolved to
/// [Country]; cities decode directly; `bareSlugOwners` and `genres` are absent
/// from an older server's catalog.
struct CatalogBody: Decodable {
    let countries: [CountryDTO]
    let cities: [City]
    let bareSlugOwners: [String: String]?
    let genres: [String: [String]]?

    typealias Resolved = (countries: [Country], cities: [City], bareSlugOwners: [String: String], genreSpellings: GenreSpellings)

    func resolved() -> Resolved {
        (countries.compactMap { $0.toCountry() }, cities, bareSlugOwners ?? [:], GenreSpellings(genres ?? [:]))
    }

    static func decode(_ json: String) -> Resolved? {
        guard let data = json.data(using: .utf8),
              let body = AppLog.attempt("catalog body", { try JSONDecoder().decode(CatalogBody.self, from: data) }) else { return nil }
        return body.resolved()
    }
}

/// The bundled seed file shape: `{"etag":<server ETag>,"catalog":<body>}`.
struct CatalogEnvelope: Decodable {
    let etag: String
    let catalog: CatalogBody
}
