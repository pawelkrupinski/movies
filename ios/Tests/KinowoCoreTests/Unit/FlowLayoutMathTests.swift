import XCTest
#if canImport(CoreGraphics)
import CoreGraphics
@testable import KinowoCore

final class FlowLayoutMathTests: XCTestCase {

    /// Pills of these widths, one height, as the showtime rows lay them out.
    private func pills(_ widths: CGFloat..., height: CGFloat = 16) -> [CGSize] {
        widths.map { CGSize(width: $0, height: height) }
    }

    /// The layout at the rows' 4 pt spacing, between pills and between lines.
    private func layout(_ sizes: [CGSize], maxWidth: CGFloat) -> FlowLayoutMath.Result {
        FlowLayoutMath.layout(sizes: sizes, maxWidth: maxWidth, spacing: 4, lineSpacing: 4)
    }

    func testThreeSmallPillsStayOnLineOne() {
        let sizes = pills(50, 22, 44)
        let r = layout(sizes, maxWidth: 154)
        XCTAssertTrue(r.positions.allSatisfy { $0.y == 0 }, "expected all pills on line 1, got \(r.positions)")
        XCTAssertEqual(r.totalSize.height, 16)
    }

    func testFractionalWidthPillsCeilingFitWithinMaxWidth() {
        // Reproduces the Mandalorian + Grogu rounding regression: each
        // pill comes back at x.3 pt and the sum + spacing should still
        // fit when widths are rounded UP before the wrap check.
        let sizes = pills(50.3, 22.1, 44.2, height: 16.4)
        let r = layout(sizes, maxWidth: 130)
        XCTAssertTrue(r.positions.allSatisfy { $0.y == 0 }, "fractional pills should not wrap; got \(r.positions)")
    }

    func testFourthPillWrapsWhenItWouldOverflow() {
        let sizes = pills(50, 22, 44, 50)
        let r = layout(sizes, maxWidth: 150)
        XCTAssertEqual(r.positions[0].y, 0)
        XCTAssertEqual(r.positions[1].y, 0)
        XCTAssertEqual(r.positions[2].y, 0)
        XCTAssertGreaterThan(r.positions[3].y, 0, "4th pill should wrap, got y=\(r.positions[3].y)")
    }

    func testSingleOverlongPillStaysOnLineOneAndOverflows() {
        let sizes = [CGSize(width: 300, height: 16)]
        let r = layout(sizes, maxWidth: 100)
        XCTAssertEqual(r.positions[0], .zero, "an oversized lone pill must land at the origin")
    }

    func testEmptyInputReturnsZeroSize() {
        let r = layout([], maxWidth: 100)
        XCTAssertTrue(r.positions.isEmpty)
        XCTAssertEqual(r.totalSize, .zero)
    }

    func testCeilingRoundingMakesThreeRoundedPillsFitExactBound() {
        let sizes = Array(repeating: CGSize(width: 50.6, height: 16), count: 3)
        let fits  = layout(sizes, maxWidth: 161)
        let wraps = layout(sizes, maxWidth: 160)
        XCTAssertTrue(fits.positions.allSatisfy { $0.y == 0 }, "expected fit at 161 pt, got \(fits.positions)")
        XCTAssertGreaterThan(wraps.positions[2].y, 0, "expected wrap at 160 pt, got \(wraps.positions)")
    }

    func testTotalSizeWidthStaysWithinMaxWidthForFiniteBound() {
        let sizes = pills(50, 22, 44, 50)
        let r = layout(sizes, maxWidth: 150)
        XCTAssertLessThanOrEqual(r.totalSize.width, 150)
    }
}
#endif
