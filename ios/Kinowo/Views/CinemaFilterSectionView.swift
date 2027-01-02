import SwiftUI

/// The Filtry sheet's "Kina" section — the one cinema filter, over
/// `UserPreferences.disabledCinemas`.
///
/// A **flat** city lists every cinema as its own checkbox under a "Wszystkie
/// kina" master. A **split** city (e.g. London) groups the same universe into
/// collapsible areas, each with a tri-state checkbox that (de)selects the whole
/// area. All the state arithmetic — which boxes read on/off/mixed, and what the
/// excluded set becomes on a tap — lives in `CinemaFilterSection`; this view
/// only draws it. Mirrors Android's `CinemasSection` and the web's Filtry
/// cinema panel.
///
/// Renders nothing until the city catalog has loaded, so the sheet never shows
/// an empty "Kina" header.
struct CinemaFilterSectionView: View {
    let catalog: CinemaCatalog
    var prefs: UserPreferences
    @Environment(\.locale) private var locale

    @State private var openAreas: Set<String> = []
    private static let areaToggleSeconds = 0.18

    private var section: CinemaFilterSection {
        CinemaFilterSection(catalog: catalog, disabled: prefs.disabledCinemas)
    }

    private var languageCode: String { locale.language.languageCode?.identifier ?? "en" }

    var body: some View {
        if !catalog.cinemas.isEmpty {
            Section(header: Text("filtersheet.cinemas"), footer: footer) {
                checkboxRow(
                    check: section.allCheck,
                    label: localizedString("cinemafilter.all_cinemas", locale: locale),
                    style: .master,
                    identifier: A11y.CinemaFilter.all
                ) {
                    prefs.setDisabledCinemas(section.togglingAll())
                }
                cinemaList
            }
        }
    }

    /// Every cinema as its own row (flat city), or the areas that group them (split city).
    @ViewBuilder
    private var cinemaList: some View {
        if section.isSplit {
            ForEach(catalog.areas) { area in areaGroup(area) }
        } else {
            ForEach(catalog.seasonOrdered(catalog.cinemas), id: \.self) { cinema in
                cinemaRow(cinema, style: .cinema)
            }
        }
    }

    /// Reads out how much of the city is still shown — the same count the old
    /// bar's collapsed handle carried, now that there's no handle.
    private var footer: some View {
        Text(String(format: localizedString("cinemafilter.count", locale: locale),
                    section.enabledCount, catalog.cinemas.count))
    }

    private func areaGroup(_ area: CinemaArea) -> some View {
        let open = openAreas.contains(area.slug)
        return Group {
            HStack(spacing: 8) {
                Button {
                    prefs.setDisabledCinemas(section.toggling(area: area))
                } label: {
                    CheckGlyph(check: section.check(ofArea: area))
                }
                .buttonStyle(.plain)
                .accessibilityIdentifier("\(A11y.CinemaFilter.areaTogglePrefix).\(area.slug)")

                AreaHeaderButton(area: area, open: open) {
                    withAnimation(.easeInOut(duration: Self.areaToggleSeconds)) { openAreas.formSymmetricDifference([area.slug]) }
                }
            }

            if open {
                ForEach(catalog.seasonOrdered(area.cinemas), id: \.self) { cinema in
                    cinemaRow(cinema, style: .cinemaInArea)
                }
            }
        }
    }

    private func cinemaRow(_ cinema: String, style: RowStyle) -> some View {
        checkboxRow(
            check: section.check(ofCinema: cinema),
            label: CinemaSection.pillName(for: cinema),
            // An out-of-season venue (open-air, drive-in) says when it is back.
            subtitle: catalog.backInSeasonLine(of: cinema, language: languageCode),
            style: style,
            identifier: "\(A11y.CinemaFilter.cinemaPrefix).\(cinema)"
        ) {
            prefs.setDisabledCinemas(section.toggling(cinema: cinema))
        }
    }

    /// The "all cinemas" master row (bold), a flat city's cinema, or one indented under its area.
    private enum RowStyle { case master, cinema, cinemaInArea }

    private func checkboxRow(
        check: CinemaFilterSection.Check,
        label: String,
        subtitle: String? = nil,
        style: RowStyle,
        identifier: String,
        action: @escaping () -> Void
    ) -> some View {
        Button(action: action) {
            HStack(spacing: 8) {
                CheckGlyph(check: check)
                VStack(alignment: .leading, spacing: 1) {
                    Text(label).fontWeight(style == .master ? .semibold : .regular)
                    if let subtitle {
                        Text(subtitle).font(.caption).foregroundStyle(.secondary)
                    }
                }
                Spacer(minLength: 0)
            }
            .padding(.leading, style == .cinemaInArea ? 26 : 0)
            .contentShape(Rectangle())
        }
        .buttonStyle(.plain)
        .accessibilityIdentifier(identifier)
    }
}

/// A tri-state checkbox's symbol, muted while unticked.
private struct CheckGlyph: View {
    let check: CinemaFilterSection.Check

    var body: some View {
        Image(systemName: check.symbolName)
            .foregroundColor(check == .off ? .secondary : .accentColor)
    }
}

/// An area's name, how many cinemas it holds and a chevron that turns while it is open; a tap opens or closes it.
private struct AreaHeaderButton: View {
    let area: CinemaArea
    let open: Bool
    let toggle: () -> Void

    var body: some View {
        Button(action: toggle) {
            HStack {
                Text(area.name)
                Spacer(minLength: 0)
                Text("\(area.cinemas.count)")
                    .font(.caption)
                    .foregroundStyle(.secondary)
                Image(systemName: "chevron.down")
                    .font(.caption.weight(.semibold))
                    .rotationEffect(.degrees(open ? 180 : 0))
                    .foregroundStyle(.secondary)
            }
            .contentShape(Rectangle())
        }
        .buttonStyle(.plain)
        .accessibilityIdentifier("\(A11y.CinemaFilter.areaHeaderPrefix).\(area.slug)")
    }
}
