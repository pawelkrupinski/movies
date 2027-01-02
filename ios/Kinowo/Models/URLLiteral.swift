import Foundation

extension URL {
    /// A URL written in the source. One that does not parse is a typo no run survives: the only trap.
    init(literal: StaticString) {
        guard let url = URL(string: "\(literal)") else { preconditionFailure("not a URL: \(literal)") }
        self = url
    }
}
