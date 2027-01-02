import XCTest
@testable import KinowoCore
import KinowoTestSupport

/// The Filtry sheet's "Kina" section, as pure data. This is the single cinema
/// filter axis on both city shapes since the top-bar cinema bars were retired:
/// a flat city renders `cityCinemas` as one checkbox list, a split city renders
/// the same universe grouped into `catalog.areas`. Both mutate the one
/// `disabledCinemas` exclusion set, mirroring the web's Filtry cinema panel.
final class CinemaFilterSectionTests: XCTestCase {

    // MARK: - Shape

    func testFlatCityExposesEveryCinemaAndNoAreas() throws {
        let section = CinemaFilterSection(catalog: try vectors.get().catalogs["flat"]!.value, disabled: [])
        XCTAssertFalse(section.isSplit)
        XCTAssertEqual(section.cityCinemas.count, 3)
        XCTAssertTrue(section.catalog.areas.isEmpty)
    }

    func testSplitCityGroupsTheSameUniverseIntoAreas() throws {
        let section = CinemaFilterSection(catalog: try vectors.get().catalogs["split"]!.value, disabled: [])
        XCTAssertTrue(section.isSplit)
        XCTAssertEqual(
            Set(section.catalog.areas.flatMap(\.cinemas)),
            Set(section.cityCinemas),
            "areas must partition the city's cinema universe"
        )
    }

    // MARK: - The shared vectors
    //
    // `test/resources/cinema-filter-section.json`, which Android's CinemaFilterSectionTest and the
    // web's Filtry cinema panel read too: the same boxes read ticked, and a toggle leaves the same
    // excluded set (other cities' entries untouched), on all three.

    private struct Vectors: Decodable {
        struct Catalog: Decodable {
            struct Area: Decodable { let name: String; let slug: String; let cinemas: [String] }
            let cinemas: [String]
            let areas: [Area]
            var value: CinemaCatalog {
                CinemaCatalog(cinemas: cinemas, areas: areas.map { CinemaArea(name: $0.name, slug: $0.slug, cinemas: $0.cinemas) })
            }
        }
        struct Check: Decodable {
            let name: String; let catalog: String; let disabled: [String]
            let all: String; let enabledCount: Int
            let cinemas: [String: String]?; let areas: [String: String]?
        }
        struct Toggle: Decodable {
            let name: String; let catalog: String; let disabled: [String]
            let op: String; let target: String?; let enabled: Bool; let result: [String]
        }
        let catalogs: [String: Catalog]
        let checks: [Check]
        let toggles: [Toggle]
    }

    private func check(_ name: String) -> CinemaFilterSection.Check {
        switch name {
        case "on": return .on
        case "off": return .off
        default: return .mixed
        }
    }

    private let vectors = Result { try SharedVectors.load("cinema-filter-section.json", as: Vectors.self) }

    func testEveryCheckOfTheSharedVectors() throws {
        let v = try vectors.get()
        XCTAssertFalse(v.checks.isEmpty)
        for c in v.checks {
            let catalog = v.catalogs[c.catalog]!.value
            let section = CinemaFilterSection(catalog: catalog, disabled: Set(c.disabled))
            XCTAssertEqual(section.allCheck, check(c.all), "\(c.name): all")
            XCTAssertEqual(section.enabledCount, c.enabledCount, "\(c.name): enabledCount")
            for (cinema, state) in c.cinemas ?? [:] {
                XCTAssertEqual(section.check(ofCinema: cinema), check(state), "\(c.name): \(cinema)")
            }
            for (slug, state) in c.areas ?? [:] {
                let area = catalog.areas.first { $0.slug == slug }!
                XCTAssertEqual(section.check(ofArea: area), check(state), "\(c.name): area \(slug)")
            }
        }
    }

    func testEveryToggleOfTheSharedVectors() throws {
        let v = try vectors.get()
        XCTAssertFalse(v.toggles.isEmpty)
        for t in v.toggles {
            let catalog = v.catalogs[t.catalog]!.value
            let section = CinemaFilterSection(catalog: catalog, disabled: Set(t.disabled))
            let mark: CinemaFilterSection.Mark = t.enabled ? .ticked : .unticked
            let result: Set<String>
            switch t.op {
            case "cinema": result = section.setting(cinema: t.target!, to: mark)
            case "area": result = section.setting(area: catalog.areas.first { $0.slug == t.target }!, to: mark)
            default: result = section.settingAll(to: mark)
            }
            XCTAssertEqual(result, Set(t.result), t.name)
        }
    }

    // MARK: - a tap: fully ticked becomes unticked, anything else ticked

    private let london = CinemaCatalog(cinemas: ["A", "B", "C"], areas: [
        CinemaArea(name: "Central", slug: "central", cinemas: ["A"]),
        CinemaArea(name: "North", slug: "north", cinemas: ["B", "C"]),
    ])

    func testATapOnACinemaFlipsIt() {
        XCTAssertEqual(CinemaFilterSection(catalog: london, disabled: []).toggling(cinema: "A"), ["A"])
        XCTAssertEqual(CinemaFilterSection(catalog: london, disabled: ["A", "X"]).toggling(cinema: "A"), ["X"])
    }

    func testATapOnAnAreaUnticksItOnlyWhenFullyTicked() {
        let north = london.areas[1]
        XCTAssertEqual(CinemaFilterSection(catalog: london, disabled: []).toggling(area: north), ["B", "C"], "ticked -> unticked")
        XCTAssertEqual(CinemaFilterSection(catalog: london, disabled: ["B"]).toggling(area: north), [], "mixed -> ticked")
        XCTAssertEqual(CinemaFilterSection(catalog: london, disabled: ["B", "C", "A"]).toggling(area: north), ["A"], "unticked -> ticked")
    }

    func testATapOnTheMasterUnticksEverythingOnlyWhenFullyTicked() {
        XCTAssertEqual(CinemaFilterSection(catalog: london, disabled: []).togglingAll(), ["A", "B", "C"])
        XCTAssertEqual(CinemaFilterSection(catalog: london, disabled: ["A"]).togglingAll(), [], "mixed -> ticked")
        XCTAssertEqual(CinemaFilterSection(catalog: london, disabled: ["A", "B", "C", "other-city"]).togglingAll(), ["other-city"])
    }

    func testEachCheckHasItsSymbol() {
        XCTAssertEqual(CinemaFilterSection.Check.on.symbolName, "checkmark.square.fill")
        XCTAssertEqual(CinemaFilterSection.Check.off.symbolName, "square")
        XCTAssertEqual(CinemaFilterSection.Check.mixed.symbolName, "minus.square.fill")
    }
}
