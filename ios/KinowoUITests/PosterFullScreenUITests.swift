import XCTest

/// Covers the full-screen poster viewer on the film detail screen: tapping or
/// long-pressing the header poster presents a full-screen cover, and its close
/// button dismisses it. Mirrors the Android `DetailScreenPosterTest`.
///
/// The cover's existence is probed via its close button (`A11y.FilmDetail
/// .closeButton`) rather than the backdrop — a `Button` is always an
/// accessibility element, whereas a decorative `Color` backdrop may not surface
/// to XCUITest.
@MainActor
final class PosterFullScreenUITests: XCTestCase {
    var app: XCUIApplication!

    override func setUp() async throws {
        continueAfterFailure = false
        app = XCUIApplication()
        FixtureLaunch.intoPosterGrid(app)
    }

    override func tearDown() async throws { app = nil }

    func testTappingPosterPresentsAndDismissesFullScreenCover() throws {
        let poster = openFirstFilmAndFindPoster()
        let close = app.buttons[A11y.FilmDetail.closeButton]

        XCTAssertFalse(close.exists, "The cover must not be shown before the poster is tapped")
        poster.tap()
        XCTAssertTrue(close.waitForExistence(timeout: 5),
                      "Tapping the poster should present the full-screen cover")

        close.tap()
        XCTAssertTrue(waitForDisappearance(close, timeout: 5),
                      "Tapping close should dismiss the full-screen cover")
    }

    func testLongPressPosterPresentsFullScreenCover() throws {
        let poster = openFirstFilmAndFindPoster()
        let close = app.buttons[A11y.FilmDetail.closeButton]

        poster.press(forDuration: 0.6)
        XCTAssertTrue(close.waitForExistence(timeout: 5),
                      "Long-pressing the poster should present the full-screen cover")
    }

    func testSwipeUpDismissesFullScreenCover() throws {
        presentFullScreenCover()
        let close = app.buttons[A11y.FilmDetail.closeButton]

        // Drag the poster up past the dismiss threshold (bottom-centre → top).
        swipe(fromDy: 0.7, toDy: 0.1)
        XCTAssertTrue(waitForDisappearance(close, timeout: 5),
                      "Swiping the poster up should dismiss the full-screen cover")
    }

    func testSwipeDownDismissesFullScreenCover() throws {
        presentFullScreenCover()
        let close = app.buttons[A11y.FilmDetail.closeButton]

        // Drag the poster down past the dismiss threshold (top-centre → bottom).
        swipe(fromDy: 0.3, toDy: 0.9)
        XCTAssertTrue(waitForDisappearance(close, timeout: 5),
                      "Swiping the poster down should dismiss the full-screen cover")
    }

    // MARK: - helpers

    /// Opens the detail screen, taps the poster, and waits until the cover is up.
    private func presentFullScreenCover() {
        let poster = openFirstFilmAndFindPoster()
        poster.tap()
        XCTAssertTrue(app.buttons[A11y.FilmDetail.closeButton].waitForExistence(timeout: 5),
                      "Tapping the poster should present the full-screen cover")
    }

    /// A vertical drag across the centre of the screen — long enough to clear the
    /// viewer's dismiss threshold. Coordinate-based (not `swipeUp()`) so the
    /// travel is large and lands on the centred poster image.
    private func swipe(fromDy: CGFloat, toDy: CGFloat) {
        let start = app.coordinate(withNormalizedOffset: CGVector(dx: 0.5, dy: fromDy))
        let end = app.coordinate(withNormalizedOffset: CGVector(dx: 0.5, dy: toDy))
        start.press(forDuration: 0.05, thenDragTo: end)
    }

    private func openFirstFilmAndFindPoster() -> XCUIElement {
        FixtureLaunch.openFirstFilmDetail(app)

        let poster = app.buttons[A11y.FilmDetail.poster]
        XCTAssertTrue(poster.waitForExistence(timeout: 5), "Detail poster never appeared")
        return poster
    }

    private func waitForDisappearance(_ element: XCUIElement, timeout: TimeInterval) -> Bool {
        let gone = XCTNSPredicateExpectation(
            predicate: NSPredicate(format: "exists == false"), object: element)
        return XCTWaiter.wait(for: [gone], timeout: timeout) == .completed
    }
}
