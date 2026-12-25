@testable import KinowoCore

/// Synthetic UK cities over the picker's three levels — West Midlands as it was
/// before Dudley was folded into Birmingham, a county of two cities, beside a
/// city straight under its nation — for the picker's row tests. They exercise the
/// mechanism, not the live roster.
enum SyntheticUKCities {
    static let birmingham = City(slug: "birmingham", name: "Birmingham", lat: 52.46, lon: -1.9,
                                 country: "uk", region: "England", subregion: "West Midlands")
    static let dudley = City(slug: "dudley", name: "Dudley", lat: 52.5, lon: -2.09,
                             country: "uk", region: "England", subregion: "West Midlands")
    static let cheshire = City(slug: "cheshire", name: "Cheshire", lat: 53.29, lon: -2.5,
                               country: "uk", region: "England")
}
