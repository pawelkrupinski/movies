import XCTest
@testable import KinowoAuth

/// The native sign-in's PKCE-style verifier must hash exactly as the server
/// does, or every new-app sign-in would be refused at `/auth/exchange`.
final class PkceVerifierTests: XCTestCase {

    func testChallengeIsTheRfc7636S256OfTheVerifier() {
        // RFC 7636 appendix B — the same vector the server and Android use.
        XCTAssertEqual(PkceVerifier.challenge(for: "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk"),
                       "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM")
    }

    func testVerifiersAreFreshAndServerShaped() {
        let first = PkceVerifier.newVerifier()
        XCTAssertEqual(first.count, 43)
        XCTAssertNil(first.range(of: "[^A-Za-z0-9_-]", options: .regularExpression))
        XCTAssertNotEqual(first, PkceVerifier.newVerifier())
    }

    func testStartURLCarriesTheChallengeAndExchangeBodyTheVerifier() throws {
        let verifier = PkceVerifier.newVerifier()
        let url = try XCTUnwrap(NativeSignIn.startURL(base: URL(string: "https://kinowo.net")!, provider: "google", verifier: verifier))
        let items = URLComponents(url: url, resolvingAgainstBaseURL: false)?.queryItems ?? []
        XCTAssertEqual(url.path, "/auth/google/start")
        XCTAssertEqual(items.first { $0.name == "platform" }?.value, "ios")
        XCTAssertEqual(items.first { $0.name == "challenge" }?.value, PkceVerifier.challenge(for: verifier))

        let body = try JSONDecoder().decode([String: String].self, from: NativeSignIn.exchangeBody(code: "c", verifier: verifier))
        XCTAssertEqual(body, ["code": "c", "verifier": verifier])
    }

    private struct Boom: Error {}

    func testTheWebSessionAnswersWithItsURLItsErrorOrACancel() throws {
        let callback = URL(string: "kinowo://auth-done?code=abc")!
        XCTAssertEqual(try NativeSignIn.callbackResult(url: callback, error: nil).get(), callback)
        XCTAssertThrowsError(try NativeSignIn.callbackResult(url: callback, error: Boom()).get(), "an error wins over a URL") {
            XCTAssertTrue($0 is Boom)
        }
        XCTAssertThrowsError(try NativeSignIn.callbackResult(url: nil, error: nil).get()) {
            XCTAssertEqual(($0 as? URLError)?.code, .cancelled)
        }
    }

    func testTheCodeIsTheCallbacksCodeQueryItemOrAThrow() throws {
        XCTAssertEqual(try NativeSignIn.code(in: URL(string: "kinowo://auth-done?code=abc&x=1")!), "abc")
        XCTAssertThrowsError(try NativeSignIn.code(in: URL(string: "kinowo://auth-done?error=denied")!))
        XCTAssertThrowsError(try NativeSignIn.code(in: URL(string: "kinowo://auth-done")!))
    }

    func testTheStartURLIsRequiredNotOptional() throws {
        let base = URL(string: "https://kinowo.net")!
        XCTAssertEqual(try NativeSignIn.requireStartURL(base: base, provider: "google", verifier: "v").path, "/auth/google/start")
    }
}
