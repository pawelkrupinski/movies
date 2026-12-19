import SwiftUI

/// "Jesteś bliżej miasta X" — offer to switch the repertoire to the nearer
/// supported city. `suggestion` is set (and the prompt-key remembered) only by
/// this modifier's authorized-only location check, run on appearing and on every
/// return to the foreground (so travelling between cities mid-session offers the
/// switch as soon as the app returns), so it never fires without an existing
/// location grant. Accepting re-points the stores at the new city.
struct CitySwitchAlert: ViewModifier {
    /// Populated by the check; presenting the alert when non-nil.
    @State private var suggestion: City.CitySwitchSuggestion?
    @Environment(\.scenePhase) private var scenePhase
    @Environment(AuthService.self) private var authService
    @Environment(CatalogStore.self) private var catalog
    /// The app's one resolver, built in `KinowoApp`.
    @EnvironmentObject private var locationResolver: LocationCityResolver
    @Environment(UserPreferences.self) private var prefs
    @Environment(RepertoireStore.self) private var store
    @Environment(DetailsStore.self) private var details
    @Environment(\.locale) private var locale

    /// Authorized-only "you're nearer another city" check. No-op until a city
    /// is chosen; never prompts for location permission (`resolveIfAuthorized`
    /// returns `nil` unless already granted). Remembers the prompted pair the
    /// moment it decides to show, so the alert fires at most once per
    /// `chosen→nearest` pair whether the user accepts or declines.
    private func maybeSuggest() async {
        // A web / Apple sign-in just returned to the foreground — skip the one
        // check that would re-surface the prompt the user already answered.
        guard !authService.citySwitchSuppressor.consumeShouldSkip(),
              let chosen = prefs.selectedCity,
              suggestion == nil,
              let fix = await locationResolver.resolveIfAuthorized(),
              let found = catalog.switchSuggestion(
                chosenSlug: chosen,
                lat: fix.lat, lon: fix.lon,
                lastPromptKey: prefs.citySwitchPromptKey,
                inCountry: prefs.selectedCountry.code
              )
        else { return }
        prefs.setCitySwitchPromptKey(found.key)
        suggestion = found
    }

    /// The alert's title: the nearer city's name, empty while there is no suggestion.
    private var alertTitle: String {
        suggestion.map { String(format: localizedString("switch.nearer_title", locale: locale), $0.target.name) } ?? ""
    }

    /// Presented while a suggestion is set; dismissing it (either button) clears it.
    private var isPresented: Binding<Bool> {
        Binding(get: { suggestion != nil }, set: { if !$0 { suggestion = nil } })
    }

    func body(content: Content) -> some View {
        content
            .onAppear { Task { await maybeSuggest() } }
            .onChange(of: scenePhase) { _, phase in
                if phase == .active { Task { await maybeSuggest() } }
            }
            .alert(alertTitle, isPresented: isPresented, presenting: suggestion) { suggestion in
                Button("switch.confirm") {
                    prefs.setCity(suggestion.target.slug)
                    store.use(citySlug: suggestion.target.slug,
                              timeZone: suggestion.target.zone(fallback: prefs.selectedCountry.timeZone))
                    details.use(citySlug: suggestion.target.slug)
                }
                Button("switch.not_now", role: .cancel) {}
            } message: { suggestion in
                Text(String(format: localizedString("switch.question", locale: locale), suggestion.target.name))
            }
    }
}
