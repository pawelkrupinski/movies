import Foundation

/// The time, as a value a caller asks for once per unit of work (a load, a
/// foreground, a render pass) and passes down. Production code reaches the
/// platform's clock only through `SystemClock`, which the composition root
/// (`KinowoApp`) builds; tests hand in a fixed one.
protocol Clock: Sendable {
    func now() -> Date
}

/// The one reader of the platform's wall clock (an `adapter` row of
/// `test/resources/design-rules.tsv`): it decides nothing.
struct SystemClock: Clock {
    func now() -> Date { Date() }
}
