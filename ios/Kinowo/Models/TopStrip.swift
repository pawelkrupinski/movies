#if canImport(CoreGraphics)
import CoreGraphics
#else
// See `ListingSafeArea`: Foundation re-exports the CG types on Linux.
import Foundation
#endif

/// The strip across the top of a foldable's screen that the status bar leaves
/// empty once it is hidden: only the camera is left in it, so the top bar moves
/// up beside the camera and the strip is not lost.
///
/// Folded, the iPhone Duo's is 82 pt tall with the camera in its right corner:
/// x = 400...437 of 466 pt, inside the corner the system reserves from x = 382.
/// The bar runs up to the camera itself, not just to that corner, so it spreads
/// over the width there is (the owner, 2026-12-17).
struct TopStrip: Equatable {
    /// The bar's height when it sits in the strip; 0 leaves it below the safe area.
    let height: CGFloat
    /// The bar's distance from the window's edges, clear of the camera.
    let leading: CGFloat
    let trailing: CGFloat

    /// The bar below the safe area: every phone that keeps its status bar.
    static let unused = TopStrip(height: 0, leading: 0, trailing: 0)

    /// The narrowest room the bar's pills and Filtry fit in.
    static let narrowestBar: CGFloat = 320

    var isUsed: Bool { height > 0 }

    /// The bar's width in a window `windowWidth` wide.
    func barWidth(windowWidth: CGFloat) -> CGFloat { windowWidth - leading - trailing }

    /// The strip of a window `windowWidth` wide with `topInset` above its safe
    /// area. `occluded` are the rectangles the system reserves in it, in window
    /// coordinates. The bar takes the wider side of them, or stays below when
    /// neither side holds it (a camera in the middle).
    static func fitting(windowWidth: CGFloat, topInset: CGFloat, occluded: [CGRect]) -> TopStrip {
        let cameras = occluded.filter { region in !occluded.contains { $0 != region && region.contains($0) } }
        let inStrip = cameras.filter { $0.minY < topInset }
        let leftOfCamera = inStrip.map(\.minX).min() ?? windowWidth
        let rightOfCamera = windowWidth - (inStrip.map(\.maxX).max() ?? 0)
        guard topInset > 0, max(leftOfCamera, rightOfCamera) >= narrowestBar else { return .unused }
        return leftOfCamera >= rightOfCamera
            ? TopStrip(height: topInset, leading: 0, trailing: windowWidth - leftOfCamera)
            : TopStrip(height: topInset, leading: windowWidth - rightOfCamera, trailing: 0)
    }
}
