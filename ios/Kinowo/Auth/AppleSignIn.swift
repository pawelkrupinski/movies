import Foundation

/// What `AuthService` sends `/auth/token` after Sign in with Apple, read from the parts of the credential the
/// system hands over — pure over those parts, so the token and name rules are tested as values.
struct AppleSignIn: Equatable {
    let token: String
    /// Apple sends the name only on the first authorization of an account, and either part may be absent or empty.
    let fullName: String?

    /// `URLError.userAuthenticationRequired` when the credential carries no identity token, or one that is not UTF-8.
    static func from(identityToken: Data?, givenName: String?, familyName: String?) throws -> AppleSignIn {
        guard let identityToken, let token = String(data: identityToken, encoding: .utf8) else {
            throw URLError(.userAuthenticationRequired)
        }
        return AppleSignIn(token: token, fullName: fullName(givenName: givenName, familyName: familyName))
    }

    /// The given and family names joined by a space, or nil when neither has any text.
    static func fullName(givenName: String?, familyName: String?) -> String? {
        let parts = [givenName, familyName].compactMap { $0 }.filter { !$0.isEmpty }
        return parts.isEmpty ? nil : parts.joined(separator: " ")
    }
}
