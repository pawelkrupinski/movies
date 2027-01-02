import SwiftUI

// Filtry sheet — mirrors the web's Filtry dropdown: dimension / version radios,
// an IMAX-only toggle, and a from-hour lower bound (plus sort, hidden films,
// cinemas, name filters, city, account). Format/from-hour are ephemeral session
// state owned by ContentView; the cinema picks persist in `UserPreferences`.
// Wyczyść resets all of them, hidden films included (`ListingFilters.Cleared`).
struct FiltersSheet: View {
    @Binding var filters: ListingFilters
    var prefs: UserPreferences
    let facets: FilterFacets
    @Environment(AuthService.self) var authService
    @Environment(CatalogStore.self) var catalog
    @Environment(RepertoireStore.self) var store
    @Environment(\.dismiss) private var dismiss
    @Environment(\.locale) private var locale

    // ScrollViewReader anchor for the account section (Konto / Zaloguj się) —
    // shared across both branches so a sign-in can scroll it into view.
    private let accountAnchor = "account"

    /// "‹city›, ‹country›" for the current selection, FROZEN at the value it
    /// held when the sheet appeared — captured once (`.onAppear`) rather than
    /// read live from `prefs.selectedCity`. "Choose another city" clears that
    /// preference as part of closing the sheet (see its button below), and a
    /// live computed property would react to that clear before the dismiss
    /// animation finishes, flashing the country's DEFAULT city in for a frame
    /// where the actually-selected one belongs. Nothing else in this sheet can
    /// change the selection while it's open, so one snapshot is enough.
    @State private var currentCityLabel: String?

    private func computeCurrentCityLabel() -> String {
        let slug = prefs.selectedCity ?? catalog.defaultCity(inCountry: prefs.selectedCountry.code)?.slug ?? City.default.slug
        let cityName = catalog.cities.first { $0.slug == slug }?.name ?? slug
        // The city half stays the city's own name (never translated — see
        // `CityGate`'s country pill); the country half shares
        // `CountryDisplayName.localized` with the picker, rather than its own
        // `String(localized: "country.\(code)")` — see that helper's doc
        // comment for why the dynamic-interpolation form silently fails.
        return "\(cityName), \(CountryDisplayName.localized(prefs.selectedCountry.code, locale: locale))"
    }

    var body: some View {
        NavigationStack {
            ScrollViewReader { proxy in
                Form {
                    sortSection
                    hiddenFilmsSection

                    // Kina — the one cinema filter, over `prefs.disabledCinemas`.
                    // Sits above the name filters, mirroring the web's Filtry order.
                    // (Web's "Sale" room picker has no iOS equivalent.)
                    CinemaFilterSectionView(catalog: store.catalog, prefs: prefs)

                    NameFilterSection(title: "filtersheet.country_of_production", allEntries: facets.countries, excluded: $filters.excludedCountries)
                    NameFilterSection(title: "filtersheet.genre",                allEntries: facets.genres,    excluded: $filters.excludedGenres)
                    NameFilterSection(title: "filtersheet.director",             allEntries: facets.directors, excluded: $filters.excludedDirectors)
                    NameFilterSection(title: "filtersheet.cast",                 allEntries: facets.cast,      excluded: $filters.excludedCast)

                    FormatFilterSections(format: $filters.format, prefs: prefs)

                    clearSection
                    citySection
                    languageSection

                    // ── Account ──────────────────────────────────────
                    AccountSection(prefs: prefs)
                        .id(accountAnchor)
                }
                // After a successful sign-in (user goes nil → set), scroll the sheet
                // down to the freshly-revealed Konto section so the result of logging
                // in lands in view rather than off the bottom.
                .onChange(of: authService.user != nil) { _, loggedIn in
                    if loggedIn {
                        withAnimation { proxy.scrollTo(accountAnchor, anchor: .bottom) }
                    }
                }
                .navigationTitle("filtersheet.title")
                .navigationBarTitleDisplayMode(.inline)
                .fillsFoldableScreen()
                .toolbar { doneButton }
                .accessibilityIdentifier(A11y.FiltersSheet.root)
                .onAppear {
                    if currentCityLabel == nil { currentCityLabel = computeCurrentCityLabel() }
                }
            }
        }
        .fillsFoldableScreen()
    }

    private var doneButton: some ToolbarContent {
        ToolbarItem(placement: .confirmationAction) {
            Button("filtersheet.done") { dismiss() }
                .accessibilityIdentifier(A11y.FiltersSheet.doneButton)
        }
    }

    /// Sortowanie leads the sheet (above Ukryte filmy, matching Android). Mirrors the
    /// web's `#sort-by` dropdown: earliest showtime (default) or weighted rating.
    private var sortSection: some View {
        Section("filtersheet.sort_section") {
            Picker("filtersheet.sort_picker", selection: $filters.sort) {
                ForEach(SortOption.allCases, id: \.self) { option in
                    Text(option.label(locale: locale)).tag(option)
                }
            }
            .accessibilityIdentifier(A11y.FiltersSheet.sortPicker)
        }
    }

    /// Hidden films get a single row that pushes a child screen — the inline list would
    /// otherwise crowd out every other filter when the set grows. Row hidden entirely when
    /// the set is empty so the sheet stays uncluttered.
    @ViewBuilder
    private var hiddenFilmsSection: some View {
        if !prefs.hiddenFilms.isEmpty {
            Section {
                NavigationLink {
                    HiddenFilmsList(prefs: prefs)
                } label: {
                    HStack {
                        Text("filtersheet.hidden_films")
                        Spacer()
                        Text("\(prefs.hiddenFilms.count)")
                            .foregroundStyle(.secondary)
                    }
                }
            }
        }
    }

    private var clearSection: some View {
        Section {
            Button(role: .destructive) {
                // Reset everything that lights the Filtry button
                // (`ListingFilters.Cleared`), then close the sheet.
                let cleared = ListingFilters.Cleared(disabledCinemas: prefs.disabledCinemas,
                                                     catalog: store.catalog, films: store.films)
                filters = cleared.filters
                prefs.setDisabledCinemas(cleared.disabledCinemas)
                if !prefs.hiddenFilms.isEmpty { prefs.unhideAll() }
                dismiss()
            } label: {
                Text("filtersheet.clear")
                    .frame(maxWidth: .infinity)
            }
            .accessibilityIdentifier(A11y.FiltersSheet.clearButton)
        }
    }

    /// A single entry point back to the first-launch picker (`CityChoiceView`), replacing the
    /// inline Kraj/Miasto pickers: tapping re-arms the explicit-pick flow
    /// (`awaitExplicitCityPick`) and clears the persisted city (`clearCity`), so `CityGate`
    /// re-mounts on the country/city chooser once the sheet closes. The current city may not
    /// exist under a newly chosen country's host, so we never leave the app pointed at a
    /// stale city on a new base URL.
    private var citySection: some View {
        Section("filtersheet.city") {
            HStack {
                Text(currentCityLabel ?? computeCurrentCityLabel())
                Spacer()
            }
            .foregroundStyle(.secondary)
            Button {
                prefs.awaitExplicitCityPick()
                prefs.clearCity()
                dismiss()
            } label: {
                Text("citygate.choose_other")
                    .frame(maxWidth: .infinity)
            }
            .accessibilityIdentifier(A11y.FiltersSheet.pickAnotherCityButton)
        }
    }

    /// The UI language, fully independent of country (see `LanguageSelection`) — switching
    /// country never changes it.
    private var languageSection: some View {
        Section("filtersheet.language") {
            Picker("filtersheet.language", selection: Binding(
                get: { prefs.selectedLanguage },
                set: { prefs.setLanguage($0) }
            )) {
                ForEach(LanguageSelection.supported, id: \.self) { code in
                    Text(LanguageDisplayName.native(code)).tag(code)
                }
            }
            .accessibilityIdentifier(A11y.FiltersSheet.languagePicker)
        }
    }
}

/// The Filtry sheet's format axes — dimension, version, IMAX and the from-hour
/// lower bound — over one `FormatFilter`.
struct FormatFilterSections: View {
    @Binding var format: FormatFilter
    var prefs: UserPreferences
    @Environment(CatalogStore.self) private var catalog
    @Environment(RepertoireStore.self) private var store

    var body: some View {
        Section(header: Text("filtersheet.dimension")
            .accessibilityIdentifier(A11y.FiltersSheet.dimensionSection)) {
            Picker("filtersheet.dimension", selection: $format.dimension) {
                Text("filtersheet.all").tag("")
                Text(verbatim: "2D").tag("2D")
                Text(verbatim: "3D").tag("3D")
            }
            .pickerStyle(.segmented)
        }

        // The two choices filter on a LITERAL format token, so they carry
        // the selected country's own pair from the catalog (`OmU`/`DF` in
        // Germany, `VOSE`/`DOB` in Spain) — Poland's, hardcoded here
        // before, matched nothing anywhere else.
        let versionTokens = catalog.country(code: prefs.selectedCountry.code).versionTokens
        Section(header: Text("filtersheet.version")
            .accessibilityIdentifier(A11y.FiltersSheet.versionSection)) {
            Picker("filtersheet.version", selection: $format.language) {
                Text("filtersheet.all").tag("")
                Text("filtersheet.subtitles").tag(versionTokens.subtitled)
                Text("filtersheet.dubbing").tag(versionTokens.dubbed)
            }
            .pickerStyle(.segmented)
        }

        // Only where some loaded showtime is IMAX — elsewhere the
        // toggle could only blank the list (the web hides it too).
        if store.films.hasImaxShowtime {
            Section {
                Toggle("filtersheet.imax_only", isOn: $format.imax)
                    .accessibilityIdentifier(A11y.FiltersSheet.imaxToggle)
            }
        }

        fromHourSection
    }

    private var fromHourSection: some View {
        Section(header: Text("filtersheet.from_hour")
            .accessibilityIdentifier(A11y.FiltersSheet.fromHourSection)) {
            Picker("filtersheet.hour", selection: $format.fromHour) {
                Text("filtersheet.any_hour").tag(-1)
                ForEach(0..<24, id: \.self) { h in
                    Text(String(format: "%02d", h)).tag(h)
                }
            }
            if format.fromHour >= 0 {
                Picker("filtersheet.minute", selection: $format.fromMinute) {
                    ForEach([0, 15, 30, 45], id: \.self) { m in
                        Text(String(format: "%02d", m)).tag(m)
                    }
                }
            }
        }
    }
}

/// The Filtry sheet's account section: who is signed in (sign out, delete the
/// account) or the sign-in buttons.
struct AccountSection: View {
    var prefs: UserPreferences
    @Environment(AuthService.self) private var authService

    var body: some View {
        if let user = authService.user {
            SignedInSection(user: user, prefs: prefs)
        } else {
            SignedOutSection()
        }
    }
}

private struct SignedInSection: View {
    let user: UserProfile
    var prefs: UserPreferences
    @Environment(AuthService.self) private var authService
    // Gate the actual sign-out behind a yes/no confirmation.
    @State private var showSignOutConfirm = false
    // The server kept the account (it answered other than 2xx, or never answered).
    @State private var showDeleteAccountFailed = false

    var body: some View {
        Section("filtersheet.account") {
            HStack {
                Image(systemName: user.providerIcon)
                Text(user.accountLabel)
            }
            Button("filtersheet.sign_out") {
                showSignOutConfirm = true
            }
            .confirmationDialog(
                "filtersheet.sign_out_confirm",
                isPresented: $showSignOutConfirm,
                titleVisibility: .visible
            ) {
                Button("filtersheet.sign_out", role: .destructive) {
                    Task { await authService.signOut() }
                }
                Button("filtersheet.cancel", role: .cancel) {}
            }
            Button("filtersheet.delete_account", role: .destructive) {
                Task { await deleteAccount() }
            }
            .alert("filtersheet.delete_account", isPresented: $showDeleteAccountFailed) {
                Button("filtersheet.done", role: .cancel) {}
            } message: {
                Text("filtersheet.delete_account_failed")
            }
        }
    }

    /// Deletes the account; only when the server did, forgets what the device kept for it.
    private func deleteAccount() async {
        guard await authService.deleteAccount() else {
            showDeleteAccountFailed = true
            return
        }
        prefs.clearAllHiddenFilms()
        prefs.setDisabledCinemas([])
    }
}

private struct SignedOutSection: View {
    @Environment(AuthService.self) private var authService

    var body: some View {
        @Bindable var authService = authService
        Section("filtersheet.sign_in") {
            Button { Task { await authService.signInWithGoogle() } } label: {
                Label("filtersheet.sign_in_google", systemImage: "g.circle.fill")
            }
            Button { Task { await authService.signInWithFacebook() } } label: {
                Label("filtersheet.sign_in_facebook", systemImage: "f.circle.fill")
            }
            .alert("filtersheet.sign_in", isPresented: $authService.signInFailed) {
                Button("filtersheet.done", role: .cancel) {}
            } message: {
                Text("filtersheet.sign_in_failed")
            }
        }
    }
}
