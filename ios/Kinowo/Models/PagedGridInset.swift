#if canImport(CoreGraphics)
import CoreGraphics
#else
// See `ListingSafeArea`: Foundation re-exports the CG types on Linux.
import Foundation
#endif

/// The top padding a grid inside a paged `TabView` needs so its first row rests
/// `gap` below the pager's top edge.
///
/// iOS 27.2 lays the page's scroll view 17 pt ABOVE the pager, which would tuck
/// the first row under the top bar; iOS 27.3 lays it flush (the iPhone Duo,
/// 2026-12-17), where a fixed 17 pt left a hole under the bar. So the overlap is
/// measured: both edges are in window coordinates, nil until laid out.
enum PagedGridInset {
    static func top(pagerTop: CGFloat?, scrollTop: CGFloat?, gap: CGFloat) -> CGFloat {
        guard let pagerTop, let scrollTop else { return gap }
        return max(0, pagerTop - scrollTop) + gap
    }
}
