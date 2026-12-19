import Foundation
#if canImport(KinowoCore)
@testable import KinowoCore
#endif

/// The account's language pick — the one thing still riding the legacy
/// `/api/me/state` document now that hiddenFilms moved to `HiddenFilmsClient`
/// and disabledCinemas is device-local (see `UserPreferences.setDisabledCinemas`):
/// there's no granular endpoint for a single scalar pick, only for the two
/// sets that used to share this document with it. Mirrors Android's
/// equivalent split.
protocol LanguageClient: AnyObject, Sendable {
    /// The account's current pick, or nil if it hasn't made one.
    func fetch() async throws -> String?

    /// Push this device's explicit pick as the account's. Throws when the
    /// server did not accept it: `LanguagePushRefused` when it never will (the
    /// caller then stops owing the pick), anything else when a retry may land
    /// (the caller keeps it pending).
    func push(_ language: String) async throws
}

/// The server refused a pushed pick for good — a 400, which is what
/// `UserStateController.put` answers for a language it does not know, and no
/// amount of resending changes. Every other failure is retried: a 403 in
/// particular is as likely a Cloudflare challenge in front of the app as
/// anything the app said. Same rule as Android's `LanguagePushRefused` and the
/// web's `_languagePickRefused`.
struct LanguagePushRefused: Error, Equatable {
    let statusCode: Int

    static func isPermanent(_ statusCode: Int) -> Bool {
        statusCode == 400
    }
}

/// What the server's answers to the language sync mean — pure over the response, so the status rules
/// are tested as values and `HttpLanguageClient` only sends and reads.
enum LanguageAnswer {
    /// Throws unless `response` is the 200 that carries the account's pick.
    static func requireFetched(_ response: URLResponse) throws {
        guard let http = response as? HTTPURLResponse, http.statusCode == 200 else { throw URLError(.userAuthenticationRequired) }
    }

    /// Throws unless `response` accepted the PUT: `LanguagePushRefused` for a status that never will
    /// (retrying changes nothing), any other error for one a retry may land.
    static func requirePushed(_ response: URLResponse) throws {
        guard let http = response as? HTTPURLResponse else { throw URLError(.badServerResponse) }
        guard !(200..<300).contains(http.statusCode) else { return }
        if LanguagePushRefused.isPermanent(http.statusCode) { throw LanguagePushRefused(statusCode: http.statusCode) }
        throw URLError(.badServerResponse)
    }
}

final class HttpLanguageClient: LanguageClient {
    private let session: URLSession

    init(session: URLSession = .shared) {
        self.session = session
    }

    func fetch() async throws -> String? {
        let (data, response) = try await session.data(for: Self.stateRequest())
        try LanguageAnswer.requireFetched(response)
        return try JSONDecoder().decode(WireLanguage.self, from: data).language
    }

    // PUT /api/me/state writes only `language` (the server ignores any other
    // key). `language: String?`'s synthesized `Codable`
    // conformance already does the right thing with no extra code: encoding
    // OMITS the key when nil rather than sending an explicit JSON `null` —
    // which matters, because the server treats an absent key as "leave the
    // stored pick alone" and an explicit `null` as "clear it". This method
    // is never actually called with nothing to push, but the wire shape
    // stays correct either way.
    func push(_ language: String) async throws {
        let body = WireLanguage(language: language)
        var request = Self.stateRequest()
        request.httpMethod = "PUT"
        request.setValue("application/json", forHTTPHeaderField: "Content-Type")
        request.httpBody = try JSONEncoder().encode(body)
        let (_, response) = try await session.data(for: request)
        try LanguageAnswer.requirePushed(response)
    }

    /// `/api/me/state`, carrying the app's User-Agent like every other app request.
    private static func stateRequest() -> URLRequest {
        var request = URLRequest(url: kinowoBaseURL.appendingPathComponent("api/me/state"))
        request.setValue(KinowoUserAgent.value, forHTTPHeaderField: "User-Agent")
        return request
    }

    private struct WireLanguage: Codable {
        let language: String?
    }
}

extension StateSyncService {
    /// The app's sync, over the production HTTP clients.
    convenience init(prefs: UserPreferences, signedInUser: @escaping @MainActor () -> UserProfile?) {
        self.init(prefs: prefs, signedInUser: signedInUser, client: HttpHiddenFilmsClient(), languageClient: HttpLanguageClient())
    }
}
