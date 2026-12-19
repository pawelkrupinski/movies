import XCTest
@testable import KinowoAuth

/// What a Sign in with Apple credential becomes: the token `/auth/token` is sent, and the name Apple hands
/// over only on an account's first authorization.
final class AppleSignInTests: XCTestCase {

    func testTheTokenIsTheIdentityTokensUTF8() throws {
        let apple = try AppleSignIn.from(identityToken: Data("jwt".utf8), givenName: nil, familyName: nil)
        XCTAssertEqual(apple, AppleSignIn(token: "jwt", fullName: nil))
    }

    func testNoTokenOrANonUTF8OneIsAThrow() {
        XCTAssertThrowsError(try AppleSignIn.from(identityToken: nil, givenName: "A", familyName: "B"))
        XCTAssertThrowsError(try AppleSignIn.from(identityToken: Data([0xFF, 0xFE]), givenName: "A", familyName: "B"))
    }

    func testTheNameJoinsWhateverPartsHaveText() {
        XCTAssertEqual(AppleSignIn.fullName(givenName: "Jan", familyName: "Kowalski"), "Jan Kowalski")
        XCTAssertEqual(AppleSignIn.fullName(givenName: "Jan", familyName: nil), "Jan")
        XCTAssertEqual(AppleSignIn.fullName(givenName: "", familyName: "Kowalski"), "Kowalski")
        XCTAssertNil(AppleSignIn.fullName(givenName: nil, familyName: nil))
        XCTAssertNil(AppleSignIn.fullName(givenName: "", familyName: ""))
    }

    func testTheNameRidesWithTheToken() throws {
        let apple = try AppleSignIn.from(identityToken: Data("t".utf8), givenName: "Jan", familyName: "K")
        XCTAssertEqual(apple.fullName, "Jan K")
    }
}
