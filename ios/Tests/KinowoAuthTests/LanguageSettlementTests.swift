import XCTest
@testable import KinowoAuth
import KinowoTestSupport

/// The language decisions StateSyncService dispatches on, as plain values.
final class LanguageSettlementTests: XCTestCase {
    // `test/resources/language-settlement.json`, which the web and Android read too, so the three clients settle alike.
    private struct Vectors: Decodable {
        struct Case: Decodable {
            let why: String
            let account: String?
            let local: String?
            let adoptOnly: Bool
            let pending: String?
            let settlement: String
        }
        let cases: [Case]
    }

    private func name(_ settlement: LanguageSettlement) -> String {
        switch settlement {
        case .push: return "push"
        case .adopt: return "adopt"
        case .keep: return "keep"
        }
    }

    func testEveryCaseOfTheSharedVectors() throws {
        let cases = try SharedVectors.load("language-settlement.json", as: Vectors.self).cases
        XCTAssertFalse(cases.isEmpty)
        for c in cases {
            let settled = languageSettlement(accountLanguage: c.account, localLanguage: c.local, policy: c.adoptOnly ? .adoptOnly : .offerToAccount, pending: c.pending)
            XCTAssertEqual(c.settlement, name(settled), c.why)
        }
    }

    func testAPushCarriesThePickOwedElseThisDevicesAndAnAdoptTheAccounts() {
        XCTAssertEqual(.push("pl"), languageSettlement(accountLanguage: "de", localLanguage: "es", policy: .offerToAccount, pending: "pl"))
        XCTAssertEqual(.push("es"), languageSettlement(accountLanguage: nil, localLanguage: "es", policy: .offerToAccount, pending: nil))
        XCTAssertEqual(.adopt("de"), languageSettlement(accountLanguage: "de", localLanguage: "es", policy: .offerToAccount, pending: nil))
    }

    func testAPushLandsOnlyWhenNothingNewerIsOwedAndIsRefusedOnlyWhileStillOwed() {
        let refused = LanguagePushRefused(statusCode: 400)
        let offline = URLError(.notConnectedToInternet)
        XCTAssertEqual(.landed, languagePushOutcome(failure: nil, sent: "es", pending: "es", meanwhile: .none))
        XCTAssertEqual(.superseded, languagePushOutcome(failure: nil, sent: "es", pending: "es", meanwhile: .picked))
        XCTAssertEqual(.superseded, languagePushOutcome(failure: nil, sent: "es", pending: "de", meanwhile: .none))
        XCTAssertEqual(.refused, languagePushOutcome(failure: refused, sent: "es", pending: "es", meanwhile: .picked))
        XCTAssertEqual(.unconfirmed, languagePushOutcome(failure: refused, sent: "es", pending: "de", meanwhile: .picked))
        XCTAssertEqual(.unconfirmed, languagePushOutcome(failure: offline, sent: "es", pending: "es", meanwhile: .none))
    }

    func testAPickBackToTheAccountsValueIsOwedOnlyWhileAPushIsOnTheWire() {
        XCTAssertEqual(.alreadyHeld, localPickRoute(pick: "de", accountLanguage: "de", wire: .idle))
        XCTAssertEqual(.owed, localPickRoute(pick: "de", accountLanguage: "de", wire: .busy))
        XCTAssertEqual(.owed, localPickRoute(pick: "es", accountLanguage: "de", wire: .idle))
        XCTAssertEqual(.owed, localPickRoute(pick: "de", accountLanguage: nil, wire: .idle))
    }
}
