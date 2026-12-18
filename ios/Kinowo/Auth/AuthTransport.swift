import Foundation

/// The two things the sign-in logic needs from the world: sending a request and
/// forgetting the session cookies. The real one (`URLSessionAuthTransport`, the
/// `adapter` row of `test/resources/design-rules.tsv`) holds the URL session and
/// the cookie jar; `AccountClient` decides over what it answers, and a test
/// scripts the answers.
protocol AuthTransport: Sendable {
    /// The body and the HTTP response of `request`; throws when no response came.
    func send(_ request: URLRequest) async throws -> (data: Data, response: HTTPURLResponse)
    /// Drops every cookie stored for `base`: the signed-in session.
    func forgetCookies(for base: URL)
}
