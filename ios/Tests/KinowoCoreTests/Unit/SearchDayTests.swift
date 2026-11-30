import XCTest
@testable import KinowoCore

/// A search looks through every day: the first letter moves the listing to "All" and remembers
/// the day it was on; clearing goes back there, unless a day was picked while it ran.
final class SearchDayTests: XCTestCase {

    // The state machine: `test/resources/search-day-transitions.json`, which Android's SearchDayTest
    // reads too, so the two apps move the listing alike, step by step.

    private struct Vectors: Decodable {
        struct Step: Decodable {
            let query: String?
            let showing: String?
            let pick: Bool?
            let moveTo: String?
            let outsideOf: String?
        }
        struct Case: Decodable { let name: String; let steps: [Step] }
        let cases: [Case]
    }

    private func day(_ name: String?) -> DateFilter? {
        switch name {
        case "anytime": return .anytime
        case "today": return .today
        case "tomorrow": return .tomorrow
        case "week": return .week
        default: return nil
        }
    }

    private func vectors() throws -> Vectors {
        let root = URL(fileURLWithPath: #filePath)
            .deletingLastPathComponent()   // Unit
            .deletingLastPathComponent()   // KinowoCoreTests
            .deletingLastPathComponent()   // Tests
            .deletingLastPathComponent()   // ios
            .deletingLastPathComponent()   // repo root
        let data = try Data(contentsOf: root.appendingPathComponent("test/resources/search-day-transitions.json"))
        return try JSONDecoder().decode(Vectors.self, from: data)
    }

    func testEveryCaseOfTheSharedVectors() throws {
        let v = try vectors()
        XCTAssertFalse(v.cases.isEmpty)
        for c in v.cases {
            var searchDay = SearchDay()
            for (i, step) in c.steps.enumerated() {
                let label = "\(c.name), step \(i)"
                if step.pick == true {
                    searchDay.dayPicked()
                } else {
                    let moved = searchDay.queryChanged(to: step.query ?? "", showing: day(step.showing) ?? .anytime)
                    XCTAssertEqual(moved, day(step.moveTo), label)
                }
                XCTAssertEqual(searchDay.outsideOf, day(step.outsideOf), label)
            }
        }
    }

    func testASearchBegunOnAllMovesNothingAndDrawsNothingLighter() {
        var searchDay = SearchDay()
        XCTAssertNil(searchDay.queryChanged(to: "a", showing: .anytime))
        let zone = TimeZone(identifier: "Europe/Warsaw")!
        XCTAssertFalse(searchDay.outsideDays(now: Date(), zone: zone)?.contains(DateFilter.iso(Date())) ?? false)
    }

    func testTheDaysOutsideTheSearchedFromDay() {
        var searchDay = SearchDay()
        _ = searchDay.queryChanged(to: "a", showing: .today)
        let now = Date()
        let zone = TimeZone(identifier: "Europe/Warsaw")!
        let outside = searchDay.outsideDays(now: now, zone: zone)
        XCTAssertEqual(outside?.contains(DateFilter.iso(now)), false)
        XCTAssertEqual(outside?.contains(DateFilter.iso(now.addingTimeInterval(86_400))), true)
    }
}
