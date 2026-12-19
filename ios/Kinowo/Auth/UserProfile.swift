import Foundation

struct UserProfile: Codable {
    let displayName: String?
    let email: String?
    let avatarUrl: URL?
    let provider: String

    /// Who is signed in, as the account section reads it out: the name, else the email, else the provider.
    var accountLabel: String { displayName ?? email ?? provider }

    /// The SF Symbol of the provider they signed in with.
    var providerIcon: String {
        switch provider {
        case "apple":    "apple.logo"
        case "google":   "g.circle.fill"
        case "facebook": "f.circle.fill"
        default:         "person.circle"
        }
    }
}

/// The base URL every API + auth request is built on — the SELECTED country's
/// deployment (Poland's prod URL by default). Computed, so a country switch
/// (persisted via `CountrySelection.select`) re-points new requests without any
/// call site changing. Stores capture this at init and re-point on switch via
/// `use(country:)`.
var kinowoBaseURL: URL { CountrySelection.current().baseURL }
