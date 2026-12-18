import Foundation

/// The real `AuthTransport`: the shared URL session and the shared cookie jar,
/// built once by the composition root.
struct URLSessionAuthTransport: AuthTransport {
    func send(_ request: URLRequest) async throws -> (data: Data, response: HTTPURLResponse) {
        let (data, response) = try await URLSession.shared.data(for: request)
        guard let http = response as? HTTPURLResponse else { throw URLError(.badServerResponse) }
        return (data, http)
    }

    func forgetCookies(for base: URL) {
        let jar = HTTPCookieStorage.shared
        jar.cookies(for: base)?.forEach(jar.deleteCookie)
    }
}
