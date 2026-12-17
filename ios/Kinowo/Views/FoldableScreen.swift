import SwiftUI
import UIKit

// The app fills a foldable's whole screen (the owner, 2026-12-17): no clock,
// wifi or battery, and none of the 84 pt column the iPhone Duo keeps them in.
// Hiding the status bar alone leaves that column empty but reserved; only
// turning the vertical bar off returns its width. Other phones are unchanged.
//
// The hinge, the vertical bar and the reserved regions are iOS 27.1 SDK API:
// `#available` decides at run time, but a build against an older SDK (CI's
// latest-stable Xcode, 26.6 with the iOS 26.5 SDK: iOS #580) must not name
// them at all, so each use also sits under `#if compiler(>=6.4)`, the Swift of
// the Xcode 27 SDKs. Built there, the app is unchanged on every phone but a
// foldable, which then keeps its status bar column.

extension EnvironmentValues {
    /// Whether the app runs on a foldable, whose status bar it hides.
    @Entry var isFoldable: Bool = false
    /// The strip the hidden status bar leaves across the window's top; unused on other phones.
    @Entry var topStrip: TopStrip = .unused
}

extension View {
    /// The app's root: learns whether the phone has a hinge, and the window's
    /// `TopStrip`, for every screen below.
    func detectingFoldable() -> some View { modifier(FoldableDetector()) }

    /// One screen without the system's bars on a foldable. Each screen says it
    /// for itself: a NavigationStack follows its topmost view, a cover its own.
    func fillsFoldableScreen() -> some View { modifier(FoldableScreen()) }
}

private struct FoldableDetector: ViewModifier {
    @State private var isFoldable = false
    @State private var topStrip = TopStrip.unused

    func body(content: Content) -> some View {
        content
            .fillsFoldableScreen()
            .environment(\.isFoldable, isFoldable)
            .environment(\.topStrip, topStrip)
            .background(HingeReader { isFoldable = true })
            .background {
                if isFoldable { TopStripReader { topStrip = $0 }.ignoresSafeArea() }
            }
    }
}

private struct FoldableScreen: ViewModifier {
    @Environment(\.isFoldable) private var isFoldable

    func body(content: Content) -> some View {
        horizontalBars(content)
            .statusBarHidden(isFoldable)
            .persistentSystemOverlays(isFoldable ? .hidden : .automatic)
    }

    @ViewBuilder
    private func horizontalBars(_ content: Content) -> some View {
        #if compiler(>=6.4)
        if #available(iOS 27.1, *) {
            content.toolbarVerticalBehavior(.disabled)
        } else {
            content
        }
        #else
        content
        #endif
    }
}

/// Calls `onHinge` when the system reports a hinge, which only a foldable has.
private struct HingeReader: UIViewRepresentable {
    let onHinge: () -> Void

    func makeUIView(context: Context) -> UIView {
        let view = UIView()
        view.isUserInteractionEnabled = false
        #if compiler(>=6.4)
        if #available(iOS 27.1, *) {
            view.addInteraction(UIHingeInteraction { _, update in
                guard update.hinge != nil else { return }
                DispatchQueue.main.async { onHinge() }
            })
        }
        #endif
        return view
    }

    func updateUIView(_ view: UIView, context: Context) {}
}

/// Reports the window's `TopStrip`, read through UIKit, which lays the view out
/// again when the regions reserved in it change. SwiftUI's
/// `GeometryProxy.reservedRegions` reported no camera to the listing: it sees
/// only its own safe area.
private typealias TopStripReader = WindowReader<TopStrip, TopStripView>

private final class TopStripView: WindowReaderView<TopStrip> {
    private var reported = TopStrip.unused

    override func safeAreaInsetsDidChange() {
        super.safeAreaInsetsDidChange()
        setNeedsLayout()
    }

    override func layoutSubviews() {
        super.layoutSubviews()
        #if compiler(>=6.4)
        guard #available(iOS 27.1, *) else { return }
        let strip = TopStrip.fitting(windowWidth: bounds.width, topInset: safeAreaInsets.top,
                                     occluded: reservedRegions(kind: .occlusion).map(\.frame))
        #else
        let strip = TopStrip.unused
        #endif
        guard strip != reported else { return }
        reported = strip
        DispatchQueue.main.async { [weak self] in self?.onChange?(strip) }
    }
}
