import Foundation

/// Where the first-launch city gate stands: asking the device where it is, offering the city it found for
/// confirmation, or listing the cities to pick from. Every move between the three is here, pure, so the
/// gate view only shows the stage it is in and feeds it what it learned.
enum CityGateStage: Equatable {
    /// Waiting on the location resolver.
    case resolving
    /// A usable fix named this city: confirm it, or choose another.
    case confirming(City)
    /// The manual list, with the city the device was near (if any) carried along so a deliberate pick of a
    /// different one can pre-suppress the "you're nearer …" prompt that would fire the instant the gate flips.
    case choosing(nearest: City?)

    /// Whether the user just named a country and is owed its city list.
    enum ExplicitPick { case owed, notOwed }

    /// Where the gate starts: a city forced from outside (the UI tests' `KINOWO_FORCE_DETECTED_CITY`) is
    /// confirmed at once; a user who just named a country is owed that country's list — not a location fix,
    /// and not the permission dialog taking one would raise; otherwise the resolver is asked.
    static func start(forced: City?, explicitPick: ExplicitPick) -> CityGateStage {
        if let forced { return .confirming(forced) }
        return explicitPick == .owed ? .choosing(nearest: nil) : .resolving
    }

    /// The stage after the resolver answered: the city it found, or the list when it found none.
    static func located(_ city: City?) -> CityGateStage {
        city.map { .confirming($0) } ?? .choosing(nearest: nil)
    }

    /// The stage after "choose another": the list, still carrying the city that was offered.
    func choosingOther() -> CityGateStage {
        guard case .confirming(let offered) = self else { return self }
        return .choosing(nearest: offered)
    }
}
