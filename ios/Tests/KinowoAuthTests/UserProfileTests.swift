import XCTest
@testable import KinowoAuth

/// What the Filtry account section reads out about the signed-in user.
final class UserProfileTests: XCTestCase {

    private func profile(name: String? = nil, email: String? = nil, provider: String = "google") -> UserProfile {
        UserProfile(displayName: name, email: email, avatarUrl: nil, provider: provider)
    }

    func testTheLabelIsTheNameElseTheEmailElseTheProvider() {
        XCTAssertEqual(profile(name: "Jan", email: "j@x.pl").accountLabel, "Jan")
        XCTAssertEqual(profile(email: "j@x.pl").accountLabel, "j@x.pl")
        XCTAssertEqual(profile(provider: "facebook").accountLabel, "facebook")
    }

    func testEachProviderHasItsSymbolAndAnUnknownOneAGenericPerson() {
        XCTAssertEqual(profile(provider: "apple").providerIcon, "apple.logo")
        XCTAssertEqual(profile(provider: "google").providerIcon, "g.circle.fill")
        XCTAssertEqual(profile(provider: "facebook").providerIcon, "f.circle.fill")
        XCTAssertEqual(profile(provider: "github").providerIcon, "person.circle")
    }
}
