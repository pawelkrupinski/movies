import AuthenticationServices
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
        await AppLog.attempt("/api/me") { () -> UserProfile? in
            let (data, response) = try await transport.send(AuthRequests.me(base: base))
            guard response.statusCode == 200 else { return nil }
            return try JSONDecoder().decode(UserProfile.self, from: data)
        } ?? nil
    }

    /// Tells the server to end the session (its answer is not awaited for), then forgets the cookies.
    func signOut(base: URL) async {
        _ = await AppLog.attempt("sign-out") { try await transport.send(AuthRequests.logout(base: base)) }
        transport.forgetCookies(for: base)
    }

    /// Sends `DELETE /api/me`; true only for a 2xx, after which the cookies are forgotten. The server
    /// answers 503 when its user store is unreachable and the account was not deleted (the session is
    /// kept); that, any other status and a network error all mean the account is still there, so the
    /// caller keeps the user signed in.
    func deleteAccount(base: URL) async -> Bool {
        let answer = await AppLog.attempt("account deletion") { try await transport.send(AuthRequests.deleteAccount(base: base)) }
        guard let response = answer?.response, (200..<300).contains(response.statusCode) else { return false }
        transport.forgetCookies(for: base)
        return true
    }
}

/// One sign-in, from the tap to the adopted profile. One the user called off is no failure; any other is logged
/// at error with what went wrong and answered true, so the screen says so.
enum SignInAttempt {
    @MainActor
    static func failed(provider: String, _ perform: @MainActor () async throws -> Void) async -> Bool {
        do {
            try await perform()
            return false
        } catch {
            if calledOff(error) { return false }
            AppLog.failure("\(provider) sign-in", error, at: .error)
            return true
        }
    }

    /// Whether `error` is the user closing the sign-in sheet.
    static func calledOff(_ error: Error) -> Bool {
        (error as? ASAuthorizationError)?.code == .canceled
            || (error as? ASWebAuthenticationSessionError)?.code == .canceledLogin
            || (error as? URLError)?.code == .cancelled
    }
}
