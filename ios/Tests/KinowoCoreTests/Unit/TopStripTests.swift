import XCTest
@testable import KinowoCore

final class TopStripTests: XCTestCase {

    func testFoldedDuoRunsTheBarUpToItsCornerCamera() {
        // What iOS reports there: the camera itself and the corner reserved around it.
        let strip = TopStrip.fitting(windowWidth: 466, topInset: 82, occluded: [
            CGRect(x: 400, y: 29, width: 37, height: 37), CGRect(x: 382, y: 0, width: 84, height: 82)])
        XCTAssertEqual(strip, TopStrip(height: 82, leading: 0, trailing: 66))
        XCTAssertEqual(strip.barWidth(windowWidth: 466), 400)
    }

    func testACameraOnTheLeftPutsTheBarOnItsRight() {
        let strip = TopStrip.fitting(windowWidth: 466, topInset: 82, occluded: [CGRect(x: 0, y: 0, width: 84, height: 82)])
        XCTAssertEqual(strip, TopStrip(height: 82, leading: 84, trailing: 0))
    }

    func testACentredCameraLeavesTheBarBelowTheStrip() {
        let strip = TopStrip.fitting(windowWidth: 466, topInset: 62, occluded: [CGRect(x: 170, y: 14, width: 126, height: 37)])
        XCTAssertEqual(strip, .unused)
    }

    func testWhatIsReservedBelowTheStripDoesNotNarrowTheBar() {
        let strip = TopStrip.fitting(windowWidth: 669, topInset: 40, occluded: [CGRect(x: 300, y: 400, width: 69, height: 100)])
        XCTAssertEqual(strip, TopStrip(height: 40, leading: 0, trailing: 0))
    }

    func testNoInsetIsNoStrip() {
        XCTAssertEqual(TopStrip.fitting(windowWidth: 951, topInset: 0, occluded: []), .unused)
    }
}
