import Foundation
#if canImport(KinowoCore)
@testable import KinowoCore
#endif

/// The sign-in decisions over what the server answers, outside the app-only
/// `AuthService` (which needs AuthenticationServices) so `swift test` can drive
/// them against a scripted `AuthTransport`.
struct AccountClient: Sendable {
    let transport: AuthTransport

    /// The profile a sign-in request (`AuthRequests.exchange` / `.token`) is answered with;
    /// throws unless the answer is a 2xx carrying one.
    func signIn(_ request: URLRequest) async throws -> UserProfile {
        let (data, response) = try await transport.send(request)
        guard (200..<300).contains(response.statusCode) else { throw URLError(.userAuthenticationRequired) }
        return try JSONDecoder().decode(UserProfile.self, from: data)
    }

    /// The signed-in profile, or nil unless the server answers 200 with one.
    func me(base: URL) async -> UserProfile? {
        guard let (data, response) = try? await transport.send(AuthRequests.me(base: base)),
              response.statusCode == 200 else { return nil }
        return try? JSONDecoder().decode(UserProfile.self, from: data)
    }

    /// Tells the server to end the session (its answer is not awaited for), then forgets the cookies.
    func signOut(base: URL) async {
        _ = try? await transport.send(AuthRequests.logout(base: base))
        transport.forgetCookies(for: base)
    }

    /// Sends `DELETE /api/me`; true only for a 2xx, after which the cookies are forgotten. The server
    /// answers 503 when its user store is unreachable and the account was not deleted (the session is
    /// kept); that, any other status and a network error all mean the account is still there, so the
    /// caller keeps the user signed in.
    func deleteAccount(base: URL) async -> Bool {
        guard let (_, response) = try? await transport.send(AuthRequests.deleteAccount(base: base)),
              (200..<300).contains(response.statusCode) else { return false }
        transport.forgetCookies(for: base)
        return true
    }
}
