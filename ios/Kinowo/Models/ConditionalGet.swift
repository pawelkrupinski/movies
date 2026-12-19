import Foundation
#if canImport(FoundationNetworking)
import FoundationNetworking
#endif

/// A request's outcome as a value, so what it means is decided after it, not inside the `do` / `catch`
/// that sent it.
enum Attempt {
    static func of<T>(isolation: isolated (any Actor)? = #isolation, _ work: () async throws -> T) async -> Result<T, Error> {
        do { return .success(try await work()) } catch { return .failure(error) }
    }

    /// `request` over `session`, as a value: the body and answer, or why there are none.
    static func send(_ request: URLRequest, over session: URLSession) async -> Result<(Data, URLResponse), Error> {
        await of { try await session.data(for: request) }
    }
}

/// What one `ConditionalListEndpoint.fetch` came back with.
enum ConditionalFetchOutcome<Payload: Sendable>: Sendable {
    /// A 2xx body, already written to the disk cache.
    case fresh([Payload])
    /// 304: the cached body is current. Carries that body when the caller
    /// said it holds nothing (see `ConditionalPayloadCache.bodyForNotModified`),
    /// nil when the caller's copy should stand.
    case notModified(cached: [Payload]?)
    /// The endpoint was re-pointed (city/country switch) while this request
    /// was in flight — its answer belongs to the OLD city and must be dropped.
    case superseded

    /// What a store does with it.
    enum Adoption {
        /// Nothing: the answer is the old city's.
        case dropped
        /// The caller's own copy is current (a 304 where it already holds the body).
        case standing
        /// These rows replace the caller's.
        case replaced([Payload])
    }

    var adoption: Adoption {
        switch self {
        case .fresh(let rows), .notModified(cached: let rows?): .replaced(rows)
        case .notModified(cached: nil): .standing
        case .superseded: .dropped
        }
    }
}

/// The `/{city}/api/{endpoint}` list fetch's two pure halves — the request it sends and what its answer
/// means — which `ConditionalListEndpoint` runs between its reads and its writes.
enum ConditionalGet {
    /// The `GET` of `url`, conditional on the cached body's `Last-Modified` when there is one.
    static func request(url: URL, lastModified: String?) -> URLRequest {
        var request = URLRequest(url: url)
        request.setValue(KinowoUserAgent.value, forHTTPHeaderField: "User-Agent")
        request.cachePolicy = .reloadIgnoringLocalCacheData
        if let lastModified { request.setValue(lastModified, forHTTPHeaderField: "If-Modified-Since") }
        return request
    }

    /// What the answer comes to.
    enum Reply<Payload> {
        /// 304: the cached body is current.
        case notModified
        /// A 2xx whose body decodes: the payload, the body's bytes and the `Last-Modified` to cache them under.
        case fresh([Payload], body: Data, lastModified: String?)
        /// The endpoint was re-pointed while the request was in flight: the answer (or failure) is the old city's.
        case superseded
        /// A transport failure, a non-HTTP or error-status answer, or a body that does not decode.
        case failed(Error)
    }

    /// The reply to a request sent to `sentURL` while the endpoint now points at `currentURL`: a re-pointed
    /// endpoint drops whatever came back, success or failure alike.
    static func reply<Payload: Decodable>(_ attempt: Result<(Data, URLResponse), Error>, sentURL: URL,
                                          currentURL: URL) -> Reply<Payload> {
        guard sentURL == currentURL else { return .superseded }
        do {
            let (data, response) = try attempt.get()
            guard let http = response as? HTTPURLResponse else { throw URLError(.badServerResponse) }
            if http.statusCode == 304 { return .notModified }
            guard (200..<300).contains(http.statusCode) else { throw URLError(.badServerResponse) }
            let decoded = try JSONDecoder().decode([Payload].self, from: data)
            return .fresh(decoded, body: data, lastModified: http.value(forHTTPHeaderField: "Last-Modified"))
        } catch {
            return .failed(error)
        }
    }
}
