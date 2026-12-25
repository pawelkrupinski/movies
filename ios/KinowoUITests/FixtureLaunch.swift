import XCTest

/// A deterministic launch into the film grid, shared by the suites that need to
/// be ON the listing before they can assert anything.
///
/// Launching with just `-UITests 1` is not enough: nothing pins a city, so on a
/// simulator with no persisted choice the app stops at the CityGate and the grid
/// never appears. That made those suites quietly dependent on some earlier test
/// having picked a city, and fail outright whenever they ran first or on a fresh
/// simulator. Forcing the city — and serving the offline fixture repertoire, so
/// nothing rides on live network timing or on the listing being non-empty late
/// at night — is what makes them reproducible.
@MainActor
enum FixtureLaunch {

    /// Launch `app` on `city`'s fixture listing (the caller waits for the grid).
    ///
    /// `country` and `language` are independent (see `LanguageSelection`) and
    /// land in `UserDefaults`' ARGUMENT domain, which outranks anything
    /// persisted on the simulator:
    ///
    /// - `-selectedCountryCode` is `CountrySelection.key` — read directly by
    ///   `CountrySelection.current`.
    /// - `-selectedLanguageCode` is `LanguageSelection.key` — read directly by
    ///   `LanguageSelection.explicit`, so it wins step 1 of the resolution
    ///   algorithm regardless of the device's own preferred language.
    /// - `-AppleLanguages` / `-AppleLocale` additionally fix the bundle's
    ///   localization (what `String(localized:)` resolves against) and
    ///   `Locale.preferredLanguages` at process start, so one consistent
    ///   language lands on the very first launch with no relaunch dance.
    static func intoGrid(
        _ app: XCUIApplication,
        country: String = "pl",
        language: String = "pl",
        city: String = "warszawa",
        environment: [String: String] = [:]
    ) {
        app.launchEnvironment["KINOWO_UITEST_FIXTURE"] = "1"
        intoCity(app, country: country, language: language, city: city, environment: environment)
    }

    /// Launch `app` straight onto `city`'s repertoire — the live one unless
    /// `KINOWO_UITEST_FIXTURE` is set — without passing through the CityGate.
    ///
    /// The city is pinned like the country (`-selectedCity`, read once by
    /// `UserPreferences.init`), so whatever an earlier suite persisted cannot
    /// leak in, and no tap is spent getting past the gate. Confirming it with a
    /// tap was the one synthesized gesture every such test paid, and a
    /// synthesized touch is occasionally lost below the app: in local run
    /// 2026-09-25 backboardd registered XCTest's virtual digitizer twice
    /// ("unknown digitizer"), dropped the touch's move/up ("didn't see a previous
    /// touch down"), and the gate stayed up, failing
    /// `testGermanyRendersGermanDetailCaptions` with "Grid never appeared" (1 of
    /// ~150 gestures in that run). The gate's own suites still tap it.
    ///
    /// `KINOWO_FORCE_DETECTED_CITY` stays set so a test that re-arms the gate
    /// in-session (a country switch, "pick another city") lands on the confirm
    /// screen instead of a CoreLocation permission dialog.
    static func intoCity(
        _ app: XCUIApplication,
        country: String = "pl",
        language: String = "pl",
        city: String,
        environment: [String: String] = [:]
    ) {
        pinCountryAndLanguage(app, country: country, language: language)
        app.launchArguments += ["-selectedCity", city]
        app.launchEnvironment["KINOWO_FORCE_DETECTED_CITY"] = city
        for (key, value) in environment { app.launchEnvironment[key] = value }
        app.launch()
    }

    /// Mark `app` as a UI-test launch and pin its country and UI language in
    /// `UserDefaults`' ARGUMENT domain (see `intoGrid` for what each key does).
    ///
    /// Every suite that launches the app must go through this (or `intoGrid`),
    /// never a bare `-UITests 1`: the simulator keeps whatever an EARLIER suite
    /// persisted — `CountySubregionPickerUITests` switches to the UK under
    /// English — so an unpinned launch would fetch `showtimes.cc/uk/warszawa`
    /// (a 404, "Couldn't load showtimes") and render English day labels,
    /// failing on run order alone. Only a suite that changes country through
    /// the UI itself may skip it, since the argument domain would override
    /// that change.
    static func pinCountryAndLanguage(
        _ app: XCUIApplication,
        country: String = "pl",
        language: String = "pl"
    ) {
        app.launchArguments += [
            "-UITests", "1",
            "-selectedCountryCode", country,
            "-selectedLanguageCode", language,
            "-AppleLanguages", "(\(language))",
            "-AppleLocale", language,
        ]
    }

    /// The first film card — the marker that the grid has actually rendered.
    static func firstFilmCard(_ app: XCUIApplication) -> XCUIElement {
        app.descendants(matching: .any)
            .matching(identifier: A11y.FilmGrid.cell)
            .firstMatch
    }
}

// MARK: - what the suites do right after launching

extension FixtureLaunch {

    /// Launch into the fixture grid on the "Wszystkie" day and wait for it to fill, so the grid has
    /// cards whatever the hour (late in the evening "Dziś" can be empty; see ios uitests-at-night).
    /// The tap pages the listing's TabView; waiting for the pill to be the selected one keeps the
    /// caller's first gesture from landing on the page change itself.
    static func intoAnytimeGrid(_ app: XCUIApplication, environment: [String: String] = [:]) {
        intoGrid(app, environment: environment)
        let anytime = app.buttons[A11y.TopBar.datePillAnytime]
        XCTAssertTrue(anytime.waitForExistence(timeout: 30), "Top bar never appeared")
        anytime.tap()
        let selected = XCTNSPredicateExpectation(predicate: NSPredicate(format: "isSelected == true"), object: anytime)
        XCTAssertEqual(XCTWaiter.wait(for: [selected], timeout: 10), .completed, "Wszystkie never became the selected day")
        XCTAssertTrue(firstFilmCard(app).waitForExistence(timeout: 30), "Grid never filled after switching to Wszystkie")
    }

    /// `intoAnytimeGrid` with the poster fixture seeded: every card has an image in the cache.
    static func intoPosterGrid(_ app: XCUIApplication) {
        intoAnytimeGrid(app, environment: ["KINOWO_UITEST_SEED_POSTER": "1"])
    }

    /// Tap the first card's poster region and wait for the detail screen. The poster (top of the
    /// card) is the spot with no interactive child: the rating links and showtime chips keep their
    /// own hit areas, so a centre tap can land on one of those instead of the NavigationLink.
    static func openFirstFilmDetail(_ app: XCUIApplication, timeout: TimeInterval = 10) {
        let card = firstFilmCard(app)
        XCTAssertTrue(card.waitForExistence(timeout: 30), "Grid never appeared")
        card.coordinate(withNormalizedOffset: CGVector(dx: 0.5, dy: 0.18)).tap()
        let title = app.descendants(matching: .any)
            .matching(identifier: A11y.Tuning.detailTitle)
            .firstMatch
        XCTAssertTrue(title.waitForExistence(timeout: timeout), "Detail screen never opened")
    }

    /// Launch onto the first-launch gate's confirm screen: no persisted city, and a detected
    /// Warszawa so there is no CoreLocation dialog or resolve timeout.
    static func intoCityGate(_ app: XCUIApplication, environment: [String: String] = [:]) {
        pinCountryAndLanguage(app)
        app.launchEnvironment["KINOWO_CLEAR_CITY"] = "1"
        app.launchEnvironment["KINOWO_FORCE_DETECTED_CITY"] = "warszawa"
        for (key, value) in environment { app.launchEnvironment[key] = value }
        app.launch()
    }

    /// `intoCityGate`, then "choose another city" into the manual picker.
    static func intoManualCityPicker(_ app: XCUIApplication, environment: [String: String] = [:]) {
        intoCityGate(app, environment: environment)
        let chooseOther = app.buttons[A11y.CityGate.chooseOtherButton]
        XCTAssertTrue(chooseOther.waitForExistence(timeout: 10),
                      "Confirm screen never offered the 'choose another city' button")
        chooseOther.tap()
    }

    /// Swipe up until `element` is in the accessibility tree: a SwiftUI List/Form materializes its
    /// rows lazily, so one near the bottom is absent until scrolled to.
    static func scrollIntoView(_ element: XCUIElement, in app: XCUIApplication, missing: String) {
        for _ in 0..<8 where !element.exists {
            app.swipeUp()
        }
        XCTAssertTrue(element.exists, missing)
    }

    /// From the open Filtry sheet: tap "Choose another city" and wait for the gate to re-arm on its
    /// confirm screen. Returns the button it tapped.
    @discardableResult
    static func tapPickAnotherCity(_ app: XCUIApplication) -> XCUIElement {
        let pickButton = app.buttons[A11y.FiltersSheet.pickAnotherCityButton]
        scrollIntoView(pickButton, in: app, missing: "Filtry never showed the 'Choose another city' button")
        pickButton.tap()
        let confirm = app.buttons[A11y.CityGate.confirmButton]
        XCTAssertTrue(confirm.waitForExistence(timeout: 10), "CityGate never re-armed after 'Choose another city'")
        return pickButton
    }

    /// On the grid: Filtry → "Choose another city" → the manual picker.
    static func openManualPickerFromFilters(_ app: XCUIApplication) {
        app.buttons[A11y.TopBar.filtryButton].tap()
        tapPickAnotherCity(app)
        app.buttons[A11y.CityGate.chooseOtherButton].tap()
    }

    /// In the manual picker: type `query` into the search field and tap the city button named
    /// `city`. A city below the fold of the alphabetical list is not in the accessibility tree
    /// until the query narrows to it.
    static func pickCity(_ app: XCUIApplication, searching query: String, named city: String) {
        let search = app.textFields[A11y.CityGate.searchField]
        XCTAssertTrue(search.waitForExistence(timeout: 10), "No search field on the picker")
        search.tap()
        search.typeText(query)
        let button = app.buttons[city]
        XCTAssertTrue(button.waitForExistence(timeout: 10), "Poland's city list never showed \(city)")
        button.tap()
    }
}

extension XCUIApplication {

    /// Every film card in the accessibility tree, including the neighbour day pages the paged
    /// TabView keeps mounted off-screen.
    var filmCards: [XCUIElement] {
        descendants(matching: .any).matching(identifier: A11y.FilmGrid.cell).allElementsBoundByIndex
    }

    /// The frames of the cards that have a real size.
    var filmCardFrames: [CGRect] {
        filmCards.map(\.frame).filter { $0.width > 1 && $0.height > 1 }
    }

    /// The cards whose real frame sits on `screen` — the current day's page, not an off-screen
    /// neighbour (those sit at minX ≈ ±screenWidth).
    func onScreenFilmCards(in screen: CGRect) -> [XCUIElement] {
        filmCards.filter { card in
            let frame = card.frame
            return frame.width > 1 && frame.height > 1
                && frame.minX >= screen.minX - 1 && frame.minX < screen.maxX && screen.intersects(frame)
        }
    }
}
