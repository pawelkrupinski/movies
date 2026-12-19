/// One local hiddenFilms edit, as `UserPreferences` reports it to its
/// `editListener` — specific enough that `StateSyncService` can call the
/// matching `HiddenFilmsClient` method directly instead of diffing a
/// before/after `Set`.
enum HiddenFilmsChange: Equatable {
    case hidden(String)
    case unhidden(String)
    case clearedAll

    /// The persisted form — see `UserPreferences.pendingHiddenFilmsChanges`.
    /// The same `hide:`/`unhide:`/`clear` tokens Android stores.
    var token: String {
        switch self {
        case .hidden(let title):   return "hide:" + title
        case .unhidden(let title): return "unhide:" + title
        case .clearedAll:          return "clear"
        }
    }

    init?(token: String) {
        if token == "clear" { self = .clearedAll }
        else if token.hasPrefix("hide:") { self = .hidden(String(token.dropFirst(5))) }
        else if token.hasPrefix("unhide:") { self = .unhidden(String(token.dropFirst(7))) }
        else { return nil }
    }
}
