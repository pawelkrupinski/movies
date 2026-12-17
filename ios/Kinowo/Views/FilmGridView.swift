import SwiftUI

private let gridColumns = [
    GridItem(.adaptive(minimum: 160, maximum: 220), spacing: 12, alignment: .top)
]

/// Breathing gap between the top bar's bottom edge and the first poster row.
/// Slashed to 1.5pt, so the first row sits almost flush under the bar.
private let breathingGapBelowBar: CGFloat = 1.5

/// Anchor id pinned to the first row of every grid. Changing a grid's
/// `scrollResetToken` (e.g. picking a different day) scrolls back to this
/// anchor so the user lands at row one of the new listing instead of being
/// stranded mid-scroll on the previous day's rows.
private let gridTopAnchorID = "kinowo.grid.top"

private extension View {
    /// Quickly animate the enclosing `ScrollViewReader` back to `gridTopAnchorID`
    /// whenever `token` changes — a brief scroll up rather than an abrupt snap.
    func resetsScrollToTop<T: Equatable>(on token: T, using proxy: ScrollViewProxy) -> some View {
        onChange(of: token) {
            withAnimation(.easeOut(duration: 0.25)) {
                proxy.scrollTo(gridTopAnchorID, anchor: .top)
            }
        }
    }
}

extension EnvironmentValues {
    /// The top edge, in the window, of the paged `TabView` a grid sits in.
    @Entry fileprivate var pagerTop: CGFloat? = nil
}

extension View {
    /// On a paged `TabView`: tells the grids on its pages where it starts (`PagedGridInset`).
    func hostsPagedGrids() -> some View { modifier(PagerTopReader()) }
}

private struct PagerTopReader: ViewModifier {
    @State private var top: CGFloat?

    func body(content: Content) -> some View {
        content
            .environment(\.pagerTop, top)
            .onGeometryChange(for: CGFloat.self, of: { $0.frame(in: .global).minY }) { top = $0 }
    }
}

/// The scroll view both grids share: its first row rests `gapBelowBar` under the
/// top bar, and a changed `resetToken` scrolls back to it.
private struct PagedGridScroll<Content: View>: View {
    let resetToken: AnyHashable
    let gapBelowBar: CGFloat
    @ViewBuilder let content: Content
    @Environment(\.pagerTop) private var pagerTop
    @State private var scrollTop: CGFloat?

    var body: some View {
        ScrollViewReader { proxy in
            ScrollView {
                content
                    .padding(.horizontal, 12)
                    .padding(.top, PagedGridInset.top(pagerTop: pagerTop, scrollTop: scrollTop, gap: gapBelowBar))
                    .padding(.bottom, 70)
                    .id(gridTopAnchorID)
            }
            .onGeometryChange(for: CGFloat.self, of: { $0.frame(in: .global).minY }) { scrollTop = $0 }
            .scrollDismissesKeyboard(.immediately)
            .scrollClipDisabled()
            .resetsScrollToTop(on: resetToken, using: proxy)
        }
    }
}

private struct EmptyRepertoireView: View {
    var body: some View {
        VStack(spacing: 8) {
            Image(systemName: "film").font(.largeTitle).foregroundStyle(.secondary)
            Text("grid.empty").foregroundStyle(.secondary)
        }
        .frame(maxWidth: .infinity, maxHeight: .infinity)
        .accessibilityElement(children: .contain)
        .accessibilityIdentifier(A11y.EmptyState.repertoire)
    }
}

struct FilmGridView: View {
    let films: [Film]
    /// Forwarded to each `FilmCardView` → `ShowingsView`: when false, the
    /// per-card cinema label is dropped (e.g. when only one cinema is in
    /// view, so naming it on every card is redundant).
    var showCinemaHeaders: Bool = true
    /// Picking a different day (or any change to this token) snaps the grid
    /// back to the top. Defaults to a constant so previews / callers that
    /// don't drive a reset opt out cleanly.
    var scrollResetToken: AnyHashable = AnyHashable(0)

    var body: some View {
        if films.isEmpty {
            EmptyRepertoireView()
        } else {
            PagedGridScroll(resetToken: scrollResetToken, gapBelowBar: breathingGapBelowBar) { gridContent }
        }
    }

    /// The film cards laid out in the production grid.
    private var gridContent: some View {
        LazyVGrid(columns: gridColumns, alignment: .leading, spacing: 12) {
            ForEach(films) { film in
                // Whole-card tap navigates to /film. Inner Buttons (⭐/✕ on the
                // poster, ★ on showtime pills) and Links (cinema-label, booking
                // URL) keep their own hit areas — SwiftUI routes the tap to the
                // innermost gesture handler, so the NavigationLink only fires on
                // the gaps between them.
                NavigationLink(value: film) {
                    FilmCardView(film: film, showCinemaHeaders: showCinemaHeaders)
                }
                .buttonStyle(.plain)
                .accessibilityIdentifier(A11y.FilmGrid.cell)
            }
        }
    }
}

/// Kina-tab layout: one section per cinema, each section holding the
/// films that play there. Mirrors the web's `_cinemaCards` shape
/// (cinema → movie → screening) — the section header announces the
/// cinema, so the inner cards run with `showCinemaHeaders=false` to
/// drop the now-redundant per-card cinema label.
///
/// `showSectionHeaders` is false when a single cinema is pinned: the pill
/// row already names it, so a per-section header would just repeat it.
struct CinemaSectionedGridView<Header: View>: View {
    let sections: [CinemaSection]
    let showSectionHeaders: Bool
    /// See `FilmGridView.scrollResetToken` — changing it (e.g. picking a
    /// different day) snaps the grid back to the top. Constant by default so
    /// the tuning screen / previews opt out.
    let scrollResetToken: AnyHashable
    let header: () -> Header
    @Environment(\.cinemaHeaderStyle) private var headerStyle

    init(sections: [CinemaSection], showSectionHeaders: Bool = true,
         scrollResetToken: AnyHashable = AnyHashable(0),
         @ViewBuilder header: @escaping () -> Header = { EmptyView() }) {
        self.sections = sections
        self.showSectionHeaders = showSectionHeaders
        self.scrollResetToken = scrollResetToken
        self.header = header
    }

    var body: some View {
        // The header's own vertical padding supplies the gap to the first poster row.
        PagedGridScroll(resetToken: scrollResetToken, gapBelowBar: 0) {
            VStack(spacing: 0) {
                header()
                if sections.isEmpty {
                    EmptyRepertoireView()
                        .frame(minHeight: 300)
                } else {
                    LazyVStack(alignment: .leading, spacing: headerStyle.sectionSpacing) {
                        ForEach(sections) { section in
                            VStack(alignment: .leading, spacing: headerStyle.headerToGrid) {
                                if showSectionHeaders {
                                    sectionHeader(CinemaSection.pillName(for: section.cinema))
                                }
                                LazyVGrid(columns: gridColumns, alignment: .leading, spacing: 12) {
                                    ForEach(section.films) { film in
                                        NavigationLink(value: film) {
                                            FilmCardView(film: film, showCinemaHeaders: false)
                                        }
                                        .buttonStyle(.plain)
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    @ViewBuilder
    private func sectionHeader(_ name: String) -> some View {
        // Matches the web's `.cinema-section-title`: #aad4ff text on a
        // thin #3a3a6e underline.
        Text(name)
            .font(.system(size: headerStyle.fontSize, weight: headerStyle.fontWeight))
            .foregroundColor(Color.kinowoLinkAccent)
            .frame(maxWidth: .infinity, alignment: .leading)
            .padding(.bottom, headerStyle.titleBottomPadding)
            .overlay(alignment: .bottom) {
                Rectangle()
                    .fill(Color.kinowoButtonFill)
                    .frame(height: headerStyle.underlineThickness)
            }
            .accessibilityIdentifier(A11y.CinemaPage.sectionHeader)
    }
}
