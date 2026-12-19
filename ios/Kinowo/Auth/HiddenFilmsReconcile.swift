import Foundation

// What StateSyncService decides about one country's hidden films, apart from the requests and the store
// writes that carry it out: values in, the writes owed out. Mirrors Android's `HiddenFilmsReconcile.kt`.

/// The validators a conditional fetch sends back: an answer's, or dropped (the next fetch is unconditional).
enum HiddenFilmsValidators: Equatable {
    case kept(etag: String, lastModified: String)
    case dropped

    init(of answer: HiddenFilmsResult) { self = .kept(etag: answer.etag, lastModified: answer.lastModified) }
}

/// The writes a fresh answer owes the local store: its set, the edit queue (nil when it stays as it is), and its validators.
struct HiddenFilmsWrites: Equatable {
    var films: Set<String>
    var queue: [HiddenFilmsChange]?
    var validators: HiddenFilmsValidators
}

/// An already migrated country: a fresh answer REPLACES the local set (the server is authoritative, so a hide
/// removed elsewhere stays removed) with its validators; "not modified" writes nothing (nil).
func refreshPlan(_ answer: HiddenFilmsFetchResult) -> HiddenFilmsWrites? {
    guard case .current(let remote) = answer else { return nil }
    return HiddenFilmsWrites(films: remote.hiddenFilms, queue: nil, validators: HiddenFilmsValidators(of: remote))
}

/// A country's first reconcile: the answer unioned with the local set, and each LOCAL-ONLY title queued after
/// `queued` as a hide, like any edit, so an edit made meanwhile is sent after it; the queue's flush then settles
/// the validators and a hide refused for good.
func unionPlan(local: Set<String>, remote: HiddenFilmsResult, queued: [HiddenFilmsChange]) -> HiddenFilmsWrites {
    let owed = local.subtracting(remote.hiddenFilms).sorted().map(HiddenFilmsChange.hidden)
    return HiddenFilmsWrites(films: local.union(remote.hiddenFilms), queue: owed.isEmpty ? nil : queued + owed,
                             validators: HiddenFilmsValidators(of: remote))
}

/// The validators once a change left the queue: its answer's when it was the last one owed and its set is
/// exactly the local one; else dropped (another device changed the set, more edits are queued, or it was refused
/// for good, `answer` nil), since they would vouch for a set this device doesn't hold.
func validatorsAfterWrite(_ answer: HiddenFilmsResult?, remaining: [HiddenFilmsChange], local: Set<String>) -> HiddenFilmsValidators {
    guard let answer, remaining.isEmpty, answer.hiddenFilms == local else { return .dropped }
    return HiddenFilmsValidators(of: answer)
}
