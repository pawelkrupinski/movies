import XCTest

/// On the iPhone Duo the app fills the whole screen (the owner, 2026-12-17): no
/// status bar, and the 84 pt column it sat in belongs to the film grid. Runs on
/// the "iPhone Duo" simulator; skipped on a phone with no hinge (CI's iPhone 17),
/// where the layout rule itself is held by `TopStripTests`.
@MainActor
final class FoldableScreenUITests: XCTestCase {
    var app: XCUIApplication!
    private let edgePadding: CGFloat = 12

    override func setUp() async throws {
        continueAfterFailure = false
        try XCTSkipIf(XCUIDevice.shared.hinge == nil, "this device has no hinge")
        XCUIDevice.shared.orientation = .portrait
        app = XCUIApplication()
        FixtureLaunch.intoGrid(app, environment: ["KINOWO_UITEST_SEED_POSTER": "1"])
        let anytime = app.buttons[A11y.TopBar.datePillAnytime]
        XCTAssertTrue(anytime.waitForExistence(timeout: 30), "Top bar never appeared")
        anytime.tap()
        XCTAssertTrue(FixtureLaunch.firstFilmCard(app).waitForExistence(timeout: 30), "Grid never filled")
    }

    override func tearDown() async throws { app = nil }

    func testTheGridSpansTheScreenAndTheTopBarSitsBesideTheCamera() throws {
        let filtry = app.buttons[A11y.TopBar.filtryButton]
        let cards = app.descendants(matching: .any).matching(identifier: A11y.FilmGrid.cell)
            .allElementsBoundByIndex.map(\.frame).filter { $0.width > 1 && $0.height > 1 }
        keepScreenshot("listing")
        let window = app.frame
        XCTAssertEqual(cards.map(\.minX).min() ?? -1, window.minX + edgePadding, accuracy: 2, "the grid's left edge")
        XCTAssertEqual(cards.map(\.maxX).max() ?? -1, window.maxX - edgePadding, accuracy: 2,
                       "the grid's right edge: the status bar's column is still reserved")
        XCTAssertEqual(cards.map(\.minY).min() ?? -1, window.minY + 82 + 1.5, accuracy: 1.5,
                       "the first poster row rests just below the 82 pt strip")
        // The camera, as iOS reports it, starts 66 pt from the right edge, in an 82 pt strip.
        let camera = window.maxX - 66
        XCTAssertLessThanOrEqual(filtry.frame.maxX, camera, "Filtry runs under the camera")
        XCTAssertGreaterThanOrEqual(filtry.frame.maxX, camera - 16, "the top bar stops short of the camera")
        XCTAssertLessThan(filtry.frame.maxY, window.minY + 82, "the top bar sits below the strip instead of in it")
        XCTAssertStatusBarHidden()
    }

    func testTheFilmScreenAndItsPosterKeepTheStatusBarHidden() throws {
        FixtureLaunch.firstFilmCard(app).coordinate(withNormalizedOffset: CGVector(dx: 0.5, dy: 0.18)).tap()
        let poster = app.buttons[A11y.FilmDetail.poster]
        XCTAssertTrue(poster.waitForExistence(timeout: 10), "Film detail never opened")
        keepScreenshot("film")
        XCTAssertStatusBarHidden()
        poster.tap()
        XCTAssertTrue(app.descendants(matching: .any)[A11y.FilmDetail.fullScreen].waitForExistence(timeout: 10))
        keepScreenshot("poster")
        XCTAssertStatusBarHidden()
    }

    func testTheFilterSheetKeepsTheStatusBarHidden() throws {
        app.buttons[A11y.TopBar.filtryButton].tap()
        Thread.sleep(forTimeInterval: 1.5)
        keepScreenshot("filters")
        XCTAssertStatusBarHidden()
        app.staticTexts["Kraj produkcji"].tap()
        Thread.sleep(forTimeInterval: 1)
        keepScreenshot("filter-list")
        XCTAssertStatusBarHidden()
    }

    /// Springboard always holds one scaled-down status bar off the screen (223 x
    /// 317 pt, not hittable); the visible one is a second.
    private func XCTAssertStatusBarHidden(line: UInt = #line) {
        let bars = XCUIApplication(bundleIdentifier: "com.apple.springboard").statusBars
        XCTAssertLessThanOrEqual(bars.count, 1, "the status bar shows", line: line)
    }

    private func keepScreenshot(_ name: String) {
        let shot = XCTAttachment(screenshot: XCUIScreen.main.screenshot())
        shot.name = name
        shot.lifetime = .keepAlways
        add(shot)
    }
}
