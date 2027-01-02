import AuthenticationServices
import OSLog
import XCTest
@testable import KinowoAuth
@testable import KinowoCore

/// A failed sign-in is seen: the screen is told, and an error is logged with what went wrong. A sheet the user
/// closed is neither.
@MainActor
final class SignInAttemptTests: XCTestCase {

    func testAFailureIsReportedAndLoggedAtErrorWithWhatWentWrong() async throws {
        let provider = "apple-\(UUID().uuidString)"
        let failed = await SignInAttempt.failed(provider: provider) { throw URLError(.userAuthenticationRequired) }

        XCTAssertTrue(failed)
        let store = try OSLogStore(scope: .currentProcessIdentifier)
        let logged = try store.getEntries()
            .compactMap { $0 as? OSLogEntryLog }
            .filter { $0.composedMessage.contains(provider) }
        XCTAssertEqual(logged.map(\.level), [.error])
        XCTAssertTrue(logged.first?.composedMessage.contains("-1013") ?? false, "the failure itself is in the line")
    }

    func testASignInThatLandsIsNoFailure() async {
        let failed = await SignInAttempt.failed(provider: "google") {}
        XCTAssertFalse(failed)
    }

    func testAClosedSheetIsNoFailure() async {
        let cancellations: [Error] = [
            URLError(.cancelled),
            ASWebAuthenticationSessionError(.canceledLogin),
            ASAuthorizationError(.canceled),
        ]
        for cancellation in cancellations {
            let failed = await SignInAttempt.failed(provider: "google") { throw cancellation }
            XCTAssertFalse(failed, "\(cancellation)")
        }
    }
}
