import Foundation

/// Holds at most one pending action — the language push's debounce: `schedule`
/// replaces whatever is waiting, which then never runs; `cancel` drops it.
/// Injected so a test can fire it without waiting on a clock.
@MainActor
protocol Debouncer: AnyObject {
    func schedule(after delay: TimeInterval, _ action: @escaping @MainActor () -> Void)
    func cancel()
}

/// The production clock: a main-actor task that sleeps out the delay.
@MainActor
final class TaskDebouncer: Debouncer {
    private var pending: Task<Void, Never>?

    func schedule(after delay: TimeInterval, _ action: @escaping @MainActor () -> Void) {
        pending?.cancel()
        pending = Task { @MainActor in
            try? await Task.sleep(for: .seconds(delay))
            guard !Task.isCancelled else { return }
            action()
        }
    }

    func cancel() {
        pending?.cancel()
        pending = nil
    }
}
