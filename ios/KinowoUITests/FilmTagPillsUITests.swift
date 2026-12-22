import XCTest

/// The film detail screen's tag pills (`FilmTagPills`): a group per tag kind the
/// showtimes vary in, and a tap narrowing the showings to the slots carrying the
/// tags pressed. Driven warm with `KINOWO_UITEST_TAGGED_SHOWTIMES`: one cinema's
/// 23:55 2D NAP, 23:56 2D DUB, 23:57 3D DUB and 23:58 3D NAP, today and tomorrow.
@MainActor
final class FilmTagPillsUITests: XCTestCase {
    var app: XCUIApplication!

    override func setUp() async throws {
        continueAfterFailure = false
        app = XCUIApplication()
        FixtureLaunch.intoGrid(app, environment: ["KINOWO_UITEST_TAGGED_SHOWTIMES": "1"])
    }

    override func tearDown() async throws { app = nil }

    func testPressingTagsKeepsOnlyTheSlotsCarryingThem() throws {
        openFirstFilm()
        for token in ["2D", "3D", "DUB", "NAP"] {
            XCTAssertTrue(pill(token).waitForExistence(timeout: 5), "No \(token) pill over the showings")
        }
        XCTAssertEqual(shownSlots(), ["23:55", "23:56", "23:57", "23:58"])

        pill("3D").tap()
        XCTAssertEqual(shownSlots(), ["23:57", "23:58"])
        pill("DUB").tap()
        XCTAssertEqual(shownSlots(), ["23:57"])
        pill("NAP").tap()   // OR within a kind
        XCTAssertEqual(shownSlots(), ["23:57", "23:58"])

        pill("3D").tap(); pill("DUB").tap(); pill("NAP").tap()
        XCTAssertEqual(shownSlots(), ["23:55", "23:56", "23:57", "23:58"])
    }

    private func openFirstFilm() {
        let card = app.descendants(matching: .any).matching(identifier: A11y.FilmGrid.cell).firstMatch
        XCTAssertTrue(card.waitForExistence(timeout: 30), "Grid never appeared")
        // The poster region: the rating links and showtime chips keep their own hit areas.
        card.coordinate(withNormalizedOffset: CGVector(dx: 0.5, dy: 0.18)).tap()
        let title = app.descendants(matching: .any).matching(identifier: A11y.Tuning.detailTitle).firstMatch
        XCTAssertTrue(title.waitForExistence(timeout: 10), "Detail screen never opened")
    }

    private func pill(_ token: String) -> XCUIElement {
        app.buttons[A11y.FilmDetail.tagPill(token)]
    }

    /// The fixture's slot times the detail screen shows, each once (it shows two days).
    private func shownSlots() -> [String] {
        ["23:55", "23:56", "23:57", "23:58"].filter { app.staticTexts[$0].exists }
    }
}
