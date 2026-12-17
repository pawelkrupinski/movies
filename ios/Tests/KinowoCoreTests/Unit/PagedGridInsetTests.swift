import XCTest
@testable import KinowoCore

final class PagedGridInsetTests: XCTestCase {
    func testAScrollViewLaidAboveThePagerIsPaddedByTheOverlap() {
        // iOS 27.2: the page's scroll view starts 17 pt above the pager.
        XCTAssertEqual(PagedGridInset.top(pagerTop: 82, scrollTop: 65, gap: 1.5), 18.5)
    }

    func testAScrollViewFlushWithThePagerGetsTheGapAlone() {
        // iOS 27.3 on the iPhone Duo.
        XCTAssertEqual(PagedGridInset.top(pagerTop: 82, scrollTop: 82, gap: 1.5), 1.5)
    }

    func testTheGapAloneWhileEitherEdgeIsUnknownOrStillMoving() {
        XCTAssertEqual(PagedGridInset.top(pagerTop: nil, scrollTop: 65, gap: 1.5), 1.5)
        XCTAssertEqual(PagedGridInset.top(pagerTop: 82, scrollTop: nil, gap: 1.5), 1.5)
        XCTAssertEqual(PagedGridInset.top(pagerTop: 82, scrollTop: 131, gap: 1.5), 1.5)
    }
}
