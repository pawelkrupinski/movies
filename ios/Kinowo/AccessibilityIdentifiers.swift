import Foundation

/// Canonical catalogue of accessibility identifiers the UI tests look up.
/// Every identifier below is attached to its view in production, and the
/// tests address elements only this way. The label-text fallbacks they used
/// to carry are gone on purpose: the UI is localized (pl / en / de), so a
/// Polish literal would only ever match a Polish-locale simulator. Anything
/// a test needs to find gets an identifier here rather than a label match.
enum A11y {
    enum TopBar {
        static let filtryButton     = "topbar.filtry"
        /// 1pt automation anchor pinned to the frosted bar's bottom edge, so
        /// tests can read the true bar bottom — the pills / Filtry button sit
        /// on the row *above* it, inside the bar's bottom padding.
        static let bottomEdge       = "topbar.bottom"
        static let datePillToday    = "topbar.date.today"
        static let datePillTomorrow = "topbar.date.tomorrow"
        static let datePillWeek     = "topbar.date.week"
        static let datePillAnytime  = "topbar.date.anytime"
    }

    enum Search {
        static let field = "search.field"
        static let clear = "search.clear"
    }

    enum FilmGrid {
        static let cell = "filmgrid.cell"
    }

    /// The long-press context menu on a card's poster. Both entries are
    /// translated, so tests must address them by identifier rather than label.
    enum FilmCard {
        static let share    = "filmcard.share"
        static let copyLink = "filmcard.copyLink"
        /// The age-rating certificate badge, present only for a film the
        /// server sent an `ageRating` for.
        static let ageRating = "filmcard.ageRating"
        /// The room bubble a showtime pill shows while held.
        static let roomTooltip = "filmcard.roomTooltip"
    }

    /// A poster rendered by `PosterChainImage` — the listing card, the
    /// detail header and the full-screen viewer all go through it, so these
    /// two identifiers say which of the two terminal states a poster is in
    /// wherever it appears.
    enum Poster {
        /// A poster that actually decoded — the primary URL or one of the
        /// fallbacks came back with image bytes.
        static let loaded  = "poster.loaded"
        /// The "Brak plakatu" placeholder: the whole chain was walked and
        /// nothing loaded.
        static let missing = "poster.missing"
    }

    /// Per-film detail screen.
    enum FilmDetail {
        /// One tag pill over the showings (`FilmTagPills`), by its token: `2D`, `DUB`, `IMAX`…
        static func tagPill(_ token: String) -> String { "filmdetail.tagPill.\(token)" }
        /// The header poster — tap or long-press opens the full-screen viewer.
        static let poster      = "filmdetail.poster"
        /// The full-screen poster cover, present only while it's shown.
        static let fullScreen  = "filmdetail.poster.fullscreen"
        /// The close button on the full-screen cover (always an accessibility
        /// element, so it's the reliable existence probe for the cover).
        static let closeButton = "filmdetail.poster.close"
        /// One pill in the external-links row under the rating badges. Shared
        /// by every pill so a test can count the row; the cinema names also
        /// appear as links further down in the showings list, which is why the
        /// row can't be addressed by label.
        static let cinemaLink  = "filmdetail.cinemaLink"
    }

    /// The Filtry sheet's "Kina" section — the cinema filter.
    enum CinemaFilter {
        /// The "all cinemas" master toggle.
        static let all = "filters.cinema.all"
        /// Prefix; a per-cinema checkbox is `"filters.cinema.\(cinema)"`.
        static let cinemaPrefix = "filters.cinema"
        /// Prefix; a split city's area (de)select toggle is
        /// `"filters.cinema.area.toggle.\(slug)"`.
        static let areaTogglePrefix = "filters.cinema.area.toggle"
        /// Prefix; a split city's area fold header is
        /// `"filters.cinema.area.header.\(slug)"`.
        static let areaHeaderPrefix = "filters.cinema.area.header"
    }

    enum FiltersSheet {
        static let root            = "filters.sheet"
        static let dimensionSection = "filters.dimension"
        static let versionSection  = "filters.version"
        static let imaxToggle      = "filters.imax"
        static let fromHourSection = "filters.fromHour"
        static let clearButton     = "filters.clear"
        static let doneButton      = "filters.done"
        /// The "Choose another city" button that replaced the inline Kraj/Miasto
        /// pickers — re-arms the first-launch chooser instead.
        static let pickAnotherCityButton = "filters.pickAnotherCity"
        static let languagePicker = "filters.language"
        static let sortPicker      = "filters.sort"
    }

    enum CinemaPage {
        static let sectionHeader = "cinema.section.header"
    }

    enum DayOverlay {
        static let label = "day.label"
    }

    enum SwipeHint {
        static let overlay = "swipe.hint"
    }

    /// First-launch city gate.
    enum CityGate {
        /// The primary "show repertoire" button on the location-confirm screen,
        /// so a UITest can measure it renders at the enlarged (`.controlSize`
        /// `.large`) size rather than the compact system default.
        static let confirmButton = "citygate.confirm.button"
        /// The "choose a different city" button on the confirm screen — a UITest
        /// taps it to reach the manual `CityChoiceView` deterministically.
        static let chooseOtherButton = "citygate.chooseOther.button"
        /// The "back to the state list" control on the second step of a grouped
        /// country's pick (the US). Only present once a state has been chosen.
        static let backToRegionsButton = "citygate.backToRegions.button"
        /// The third step's own back control — a UITest taps it to return from
        /// a subregion's city list (a UK county: Glamorgan) to its
        /// region without leaving the picker entirely.
        static let backToRegionButton = "citygate.backToRegion.button"
        /// The manual picker's own `List` (`CityChoiceView`'s body), so a test
        /// can confirm the gate re-mounted it (e.g. after "Pick another city"
        /// in Filtry) without depending on locale-specific copy.
        static let picker = "citygate.picker"
        /// The picker's own search field — a manual row rather than the
        /// native `.searchable` bar (see `CityGate.searchField`'s doc
        /// comment), so a test locates it via `app.textFields[...]` rather
        /// than `app.searchFields.firstMatch`.
        static let searchField = "citygate.search.field"
        /// The manual picker's "use my location" toolbar button — re-runs the
        /// same location resolution the first-launch gate takes, on demand.
        static let locateButton = "citygate.locate.button"
        /// The "no supported city nearby" row shown after a `locateButton` tap
        /// finds nothing within range.
        static let noNearbyLocateLabel = "citygate.noNearbyLocate.label"
    }

    enum EmptyState {
        static let repertoire = "empty.repertoire"
        static let error      = "error.repertoire"
        /// The spinner shown while a cold launch has nothing to render yet.
        static let loading    = "loading.repertoire"
    }

    /// Non-prod tuning pager only — lets the tuning UITests find a card to
    /// measure and the sliders to drag on each page.
    enum Tuning {
        /// Prefix; the nth card is `"tuning.card.\(n)"`.
        static let cardPrefix          = "tuning.card"
        static let sectionSpacingSlider = "tuning.slider.section"
        static let showingsBlockSlider = "tuning.slider.showingsBlock"
        static let dayToCinemaSlider   = "tuning.slider.dayToCinema"
        /// The controls scroll-view, so the test swipes inside the sheet to
        /// reveal a slider rather than scrolling the cards behind it.
        static let controlsScroll      = "tuning.controls"
        /// The viewport/resolution readout, parked at the top of the scroll so
        /// it scrolls away instead of permanently eating header space.
        static let resolutionReadout   = "tuning.resolution"
        /// Kina page: cinema section-header font-size slider + the page itself.
        static let cinemaHeaderFontSlider = "tuning.slider.cinemaHeaderFont"
        /// Film page: detail title font-size slider + the rendered title.
        static let detailTitleFontSlider  = "tuning.slider.detailTitleFont"
        static let detailTitle             = "tuning.detail.title"
        /// The "−" step beside a slider identified `slider`, so a test can set
        /// the slider exactly, one step at a time, where a drag cannot.
        static func stepDown(of slider: String) -> String { "\(slider).minus" }
        /// The "+" step beside a slider identified `slider`.
        static func stepUp(of slider: String) -> String { "\(slider).plus" }
        /// The "to the end" button beside a slider identified `slider`: one tap sets
        /// the slider's maximum exactly, where a synthesized drag stops short of it.
        static func toMaximum(of slider: String) -> String { "\(slider).max" }
        /// Tab labels in the page bar — let a UITest jump to a page by tap
        /// instead of relying on a swipe distance.
        static let pageTabPrefix       = "tuning.page.tab"
    }
}
