import SwiftUI
import UIKit

struct ShowingsView: View {
    let film: Film
    /// When the parent already announces the cinema (Kina tab's
    /// per-cinema section header), suppress the per-card cinema label
    /// to avoid duplication. Mirrors the web's `_filmShowings`
    /// `showCinemaHeaders` flag, which `_cinemaCards` flips to false.
    var showCinemaHeaders: Bool = true
    /// When true, showtimes beyond `maxVisibleLines` are truncated and
    /// a "… +N showtimes" label appears at the bottom. Tapping the card
    /// navigates to the film detail page (the whole card is a
    /// NavigationLink), matching the web's "więcej" behavior.
    var truncatable: Bool = false
    var maxVisibleLines: Int = 13
    /// The tag pills pressed on the film detail screen (`FilmTagPills`): only
    /// the slots carrying them show. Empty everywhere else, which shows all.
    var selectedTags: Set<String> = []
    /// The country's version of a slot naming none (`FilmTagPills.impliedVersions`),
    /// which the pills' stripped tokens and `selectedTags` read slots with.
    let impliedVersion: String?

    /// Pill rendering parameters. Defaults to `ShowtimePillMetrics`; the
    /// non-prod `ShowtimeTuningScreen` overrides it through the environment.
    @Environment(\.showtimePillStyle) private var pillStyle
    /// Vertical gaps between days / cinemas / pill rows. Defaults to the
    /// shipping layout; overridden by `ShowtimeTuningScreen`.
    @Environment(\.cardSpacingStyle) private var spacing
    /// Kept in step with the visitor's OWN language pick (`LanguageSelection`,
    /// set by `KinowoApp`'s root `.environment(\.locale)`), independent of the
    /// deployment/country — `DateLabel.format` uses it to derive the day
    /// header text instead of trusting `day.label`, which is baked once by
    /// the server in the deployment's fixed default language.
    @Environment(\.locale) private var locale
    @Environment(\.outsideDays) private var outsideDays
    @Environment(\.clock) private var clock

    var body: some View {
        let allDays = film.showings
        // One strip set for the whole card: a token every slot on it carries
        // separates no slot from any other, whichever cinema or day it sits in.
        let strippedTokens = FormatTokenFilter.tokensToStrip(allDays, impliedVersion: impliedVersion)
        // Narrowed after the strip, so pressing a tag never changes what the
        // remaining pills say — as on the web, whose pills are rendered once.
        let shownDays = FilmTagPills.filtered(allDays, selected: selectedTags, impliedVersion: impliedVersion)
        let (visibleDays, hiddenShowtimes) = truncated(shownDays, commonTokens: strippedTokens)
        let shouldTruncate = truncatable && hiddenShowtimes > 0
        let days = shouldTruncate ? visibleDays : shownDays
        // Read once for the card: a day label spells its year out only when it is another one.
        let currentYear = DateLabel.year(of: clock.now())

        VStack(alignment: .leading, spacing: spacing.showingsBlock) {
            ForEach(days, id: \.date) { dayBlock($0, strippedTokens: strippedTokens, currentYear: currentYear) }
            if shouldTruncate {
                moreLabel(hiddenShowtimes: hiddenShowtimes)
            }
        }
        // The card's content box: x runs 0…cardShowingsWidth from this VStack's
        // leading edge (which is the card's left content edge). Each pill's
        // room tooltip reads its centre in this space to clamp itself inside the
        // card rather than spilling past the edge — see `ShowtimeBadge`.
        .coordinateSpace(name: ShowtimeBadge.cardCoordinateSpace)
    }

    /// Each day is its own block so the gap below the day label
    /// (`dayToCinema`) is independent of `showingsBlock`, which spaces
    /// the cinema rows within a day and the day blocks from one
    /// another. Mirrors Android's `Showings` layout.
    private func dayBlock(_ day: DayShowings, strippedTokens: Set<String>, currentYear: Int) -> some View {
        let outside = outsideDays?.contains(day.date) ?? false
        return VStack(alignment: .leading, spacing: 0) {
            Text(DateLabel.format(isoDate: day.date, locale: locale, currentYear: currentYear).uppercased())
                .font(.system(size: 10, weight: .semibold))
                .foregroundColor(Color.white.opacity(outside ? 1 : 0.85))
                .tracking(0.5)
                .padding(.top, spacing.dayLabelTop)
            VStack(alignment: .leading, spacing: spacing.showingsBlock) {
                ForEach(day.cinemas, id: \.cinema) {
                    cinemaBlock($0, outside: outside, strippedTokens: strippedTokens)
                }
            }
            .padding(.top, spacing.dayToCinema)
        }
    }

    private func cinemaBlock(_ cinema: CinemaShowings, outside: Bool, strippedTokens: Set<String>) -> some View {
        VStack(alignment: .leading, spacing: spacing.cinemaToPills) {
            if showCinemaHeaders {
                cinemaLabel(cinema)
            }
            FlowLayout(spacing: pillStyle.interPillGap, lineSpacing: spacing.pillRowSpacing) {
                ForEach(cinema.showtimes) { st in
                    ShowtimeBadge(
                        showtime: st,
                        outside: outside,
                        displayFormat: FormatTokenFilter.filter(st.format, removing: strippedTokens)
                    )
                }
            }
        }
    }

    private func truncated(_ allDays: [DayShowings], commonTokens: Set<String>) -> (visible: [DayShowings], hidden: Int) {
        var lineCount = 0
        var visibleDays: [DayShowings] = []
        var hidden = 0
        let contentWidth = cardShowingsWidth

        for day in allDays {
            var keptCinemas: [CinemaShowings] = []
            var dayLines = 1
            for cinema in day.cinemas {
                let pillRows = Self.pillRowCount(
                    cinema.showtimes, commonTokens: commonTokens, contentWidth: contentWidth)
                let cinemaLines = 1 + pillRows
                if lineCount + dayLines + cinemaLines <= maxVisibleLines {
                    keptCinemas.append(cinema)
                    dayLines += cinemaLines
                } else {
                    hidden += cinema.showtimes.count
                }
            }
            if keptCinemas.isEmpty { continue }
            visibleDays.append(DayShowings(date: day.date, label: day.label, cinemas: keptCinemas))
            lineCount += dayLines
        }

        if hidden <= minHiddenShowtimes {
            return (allDays, 0)
        }
        return (visibleDays, hidden)
    }

    private let minHiddenShowtimes: Int = 3

    // MARK: – pill-row sizing

    /// Simulates the FlowLayout's wrap: walks pills in order, tallying
    /// the running row width against `contentWidth` and starting a
    /// new row when the next pill won't fit. Returns the row count
    /// that the on-screen layout will actually produce — no
    /// per-device special casing, just measurement.
    private static func pillRowCount(_ showtimes: [Showtime], commonTokens: Set<String> = [], contentWidth: CGFloat) -> Int {
        guard !showtimes.isEmpty else { return 0 }
        var rows = 1
        var rowWidth: CGFloat = 0
        for st in showtimes {
            let width = pillWidth(for: st, commonTokens: commonTokens)
            if rowWidth == 0 {
                rowWidth = width
            } else if rowWidth + ShowtimePillMetrics.interPillGap + width <= contentWidth {
                rowWidth += ShowtimePillMetrics.interPillGap + width
            } else {
                rows += 1
                rowWidth = width
            }
        }
        return rows
    }

    /// Rendered width of one showtime pill — delegated to
    /// `ShowtimePillMetrics`, the same CoreText-backed measurement that
    /// `ShowtimeBadge` is sized from, so this row count tracks what the
    /// `FlowLayout` actually produces pill-by-pill (no average / no fudge).
    private static func pillWidth(for st: Showtime, commonTokens: Set<String> = []) -> CGFloat {
        ShowtimePillMetrics.pillWidth(
            time: st.time,
            format: FormatTokenFilter.filter(st.format, removing: commonTokens)
        )
    }

    /// Live width of the listing viewport (`ContentView.viewportWidth`). It
    /// follows rotation and iPhone Duo fold / unfold, which change the grid's
    /// column count — and so each card's width — mid-session.
    @Environment(\.listingViewportWidth) private var viewportWidth

    /// Width available to the showings FlowLayout inside one grid card,
    /// derived from the viewport width by
    /// `ShowtimePillMetrics.cardShowingsWidth` (the same formula the
    /// fit test sweeps every iPhone width through).
    private var cardShowingsWidth: CGFloat {
        ShowtimePillMetrics.cardShowingsWidth(screenWidth: viewportWidth)
    }

    @ViewBuilder
    private func cinemaLabel(_ cinema: CinemaShowings) -> some View {
        if let url = cinema.cinemaURL {
            Link(destination: url) {
                Text("\(cinema.cinema) ↗")
                    .font(.system(size: 10))
                    .foregroundColor(.kinowoCinemaLabel)
            }
            .buttonStyle(.plain)
        } else {
            Text(cinema.cinema)
                .font(.system(size: 10))
                .foregroundColor(.kinowoCinemaLabel)
        }
    }

    @ViewBuilder
    private func moreLabel(hiddenShowtimes: Int) -> some View {
        HStack(spacing: 4) {
            Image(systemName: "ellipsis")
                .font(.system(size: 9, weight: .semibold))
            // Pluralised by the string catalog rather than in code: Polish
            // needs one/few/many where English and German need only one/other,
            // and CLDR already knows every such rule. `localizedStringWithFormat`
            // is what picks the variation for `hiddenShowtimes`.
            Text(String.localizedStringWithFormat(
                NSLocalizedString("showings.more_showtimes", comment: ""),
                hiddenShowtimes))
                .font(.system(size: 11, weight: .medium))
        }
        .foregroundColor(.kinowoCinemaLabel)
        .padding(.horizontal, 8)
        .padding(.vertical, 4)
        .background(Color.white.opacity(0.06), in: Capsule())
        .padding(.top, 6)
    }

}

private struct ShowtimeBadge: View {
    @Environment(\.openURL) private var openURL
    @Environment(\.showtimePillStyle) private var style
    @Environment(\.locale) private var locale
    let showtime: Showtime
    /// On a day a search brought in: the lighter pill.
    var outside: Bool = false
    var displayFormat: String = ""

    /// True while a long-press is held down — drives the room tooltip.
    /// Set when the long-press succeeds (≥0.3s) and cleared on release, so
    /// a quick tap never flashes the tooltip.
    ///
    /// `KINOWO_UITEST_PIN_ROOM_TOOLTIPS=1` (DEBUG builds only) starts every pill
    /// held, so a UI test can read the tooltips' frames: XCUITest only queries
    /// after a press ends, and the tooltip goes with it. Only this gesture state
    /// is stood in for; the measuring and clamping are the production path.
    #if DEBUG
    @State private var holding = ProcessInfo.processInfo.environment["KINOWO_UITEST_PIN_ROOM_TOOLTIPS"] == "1"
    #else
    @State private var holding = false
    #endif

    /// This pill's horizontal centre within the card's content box (the
    /// `cardCoordinateSpace` set on `ShowingsView`). Measured continuously so
    /// it's settled well before any hold; the room tooltip reads it to clamp
    /// itself inside the card instead of spilling past the edge.
    @State private var pillMidX: CGFloat = 0

    /// Named coordinate space `ShowingsView` pins to the card's content box.
    nonisolated static let cardCoordinateSpace = "kinowoFilmCardShowings"

    @Environment(\.listingViewportWidth) private var viewportWidth

    /// Width of the card's content box — the same value `ShowingsView` uses for
    /// its own wrap math. The card's right content edge sits at this x in
    /// `cardCoordinateSpace`.
    private var cardWidth: CGFloat {
        ShowtimePillMetrics.cardShowingsWidth(screenWidth: viewportWidth)
    }

    /// Margin the tooltip keeps from the card's left/right edges.
    private static let tooltipEdgePadding: CGFloat = 4

    // Web `.badge-time` palette, sourced from the SwiftUI-free `ShowtimePillMetrics`.
    private static let fill = Color(
        red: ShowtimePillMetrics.backgroundRGB.red,
        green: ShowtimePillMetrics.backgroundRGB.green,
        blue: ShowtimePillMetrics.backgroundRGB.blue)
    private static let pressedFill = Color(
        red: ShowtimePillMetrics.pressedBackgroundRGB.red,
        green: ShowtimePillMetrics.pressedBackgroundRGB.green,
        blue: ShowtimePillMetrics.pressedBackgroundRGB.blue)
    private static let timeColor = Color(
        red: ShowtimePillMetrics.textRGB.red,
        green: ShowtimePillMetrics.textRGB.green,
        blue: ShowtimePillMetrics.textRGB.blue)
    private static let outsideFill = Color(
        red: ShowtimePillMetrics.outsideBackgroundRGB.red,
        green: ShowtimePillMetrics.outsideBackgroundRGB.green,
        blue: ShowtimePillMetrics.outsideBackgroundRGB.blue)
    private static let outsideTimeColor = Color(
        red: ShowtimePillMetrics.outsideTextRGB.red,
        green: ShowtimePillMetrics.outsideTextRGB.green,
        blue: ShowtimePillMetrics.outsideTextRGB.blue)

    /// How long a press holds before the room name shows, and how long the tooltip takes to fade.
    private static let roomPressSeconds = 0.3
    private static let tooltipFadeSeconds = 0.1

    var body: some View {
        let room = showtime.displayRoom
        let pill = pillView(room: room)

        // A quick tap opens the booking link (when present); pressing and
        // holding reveals the room name for as long as the finger stays
        // down, mirroring the web's long-press tooltip and Android's
        // `detectTapGestures(onTap/onLongPress)`. Tap and long-press are
        // mutually exclusive, so a deliberate hold never also fires the
        // booking link on release — and a quick tap never flashes the
        // tooltip, because `holding` only flips once the press is recognised.
        if let room {
            pill
                .onTapGesture { if let url = showtime.bookingURL { openURL(url) } }
                .onLongPressGesture(minimumDuration: Self.roomPressSeconds) {
                    holding = true
                } onPressingChanged: { pressing in
                    if !pressing { holding = false }
                }
                .accessibilityHint(String(format: localizedString("showings.room_hint", locale: locale), room))
        } else if let url = showtime.bookingURL {
            Link(destination: url) { pill }
                .buttonStyle(.plain)
        } else {
            pill
        }
    }

    private func pillView(room: String?) -> some View {
        let trimmedFormat = displayFormat.trimmingCharacters(in: .whitespacesAndNewlines)
        let textColor = outside ? Self.outsideTimeColor : Self.timeColor
        return HStack(spacing: style.internalGap) {
            Text(showtime.time)
                .font(.system(size: style.timeFontSize, weight: style.timeWeight))
                .foregroundColor(textColor)
            if !trimmedFormat.isEmpty {
                Text(trimmedFormat)
                    .font(.system(size: style.formatFontSize, weight: style.formatWeight))
                    .foregroundColor(textColor.opacity(ShowtimePillMetrics.formatAlpha))
            }
        }
        .padding(.horizontal, style.horizontalInset)
        .padding(.vertical, style.verticalInset)
        .background(holding ? Self.pressedFill : outside ? Self.outsideFill : Self.fill, in: RoundedRectangle(cornerRadius: 5))
        .onGeometryChange(for: CGFloat.self, of: {
            $0.frame(in: .named(Self.cardCoordinateSpace)).midX
        }) { pillMidX = $0 }
        .overlay(alignment: Alignment(horizontal: .center, vertical: .roomTooltipBase)) {
            if holding, let room {
                roomTooltip(room)
            }
        }
        .animation(.easeOut(duration: Self.tooltipFadeSeconds), value: holding)
    }

    // Sits 15 pt above the pill (the finger is parked right on it during the
    // press-and-hold), centred over it but kept inside the card: shifted back
    // when a pill near a column edge would push it past the card's edge, and
    // wrapped onto more lines when the room is wider than the card. See
    // `ShowtimePillMetrics.roomTooltipPlacement`.
    @ViewBuilder
    private func roomTooltip(_ room: String) -> some View {
        let placement = ShowtimePillMetrics.roomTooltipPlacement(
            pillMidX: pillMidX,
            naturalWidth: Self.naturalTooltipWidth(for: room),
            cardWidth: cardWidth,
            padding: Self.tooltipEdgePadding)
        Text(room)
            .font(Self.tooltipFont)
            .foregroundColor(Color(white: 0.92))
            .multilineTextAlignment(.center)
            .fixedSize(horizontal: false, vertical: true)
            .frame(width: placement.width - 2 * Self.tooltipHorizontalPadding)
            .padding(.horizontal, Self.tooltipHorizontalPadding)
            .padding(.vertical, 9)
            .background(Color(red: 0.055, green: 0.055, blue: 0.118), in: RoundedRectangle(cornerRadius: 8))
            .overlay(
                RoundedRectangle(cornerRadius: 8)
                    .stroke(Color(red: 0.23, green: 0.23, blue: 0.43), lineWidth: 1)
            )
            .fixedSize()
            .accessibilityIdentifier(A11y.FilmCard.roomTooltip)
            // Bottom edge 15 pt above the pill's top, however many lines the
            // room wraps onto: a taller bubble grows upwards, never over the pill.
            .alignmentGuide(.roomTooltipBase) { $0[.bottom] + 15 }
            .offset(x: placement.offsetX)
            .transition(.opacity)
            .allowsHitTesting(false)
            .zIndex(1)
    }

    private static let tooltipFont = Font.system(size: 16, weight: .semibold)
    private static let tooltipHorizontalPadding: CGFloat = 14

    /// Width of the tooltip bubble with the room on one line: the text at its
    /// 16 pt semibold font plus the horizontal padding on each side.
    private static func naturalTooltipWidth(for room: String) -> CGFloat {
        let font = UIFont.systemFont(ofSize: 16, weight: .semibold)
        let textWidth = (room as NSString).size(withAttributes: [.font: font]).width
        return ceil(textWidth) + 2 * tooltipHorizontalPadding
    }
}

private extension VerticalAlignment {
    /// The line a held pill's room tooltip hangs from: the pill's top edge
    /// (the default), matched to a point 15 pt below the bubble's bottom edge.
    enum RoomTooltipBase: AlignmentID {
        static func defaultValue(in context: ViewDimensions) -> CGFloat { context[.top] }
    }

    static let roomTooltipBase = VerticalAlignment(RoomTooltipBase.self)
}
