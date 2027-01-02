import Foundation

// What StateSyncService decides about the account's language pick, apart from the requests and the store
// writes that carry it out: values in, a verdict out. The same decisions, by the same names, as the web's
// `language-sync.js` and Android's `LanguageSettlement.kt`; `languageSettlement` answers the shared cases of
// `test/resources/language-settlement.json` on all three clients.

/// What a reconcile does with the account's pick against this device's own.
enum LanguageSettlement: Equatable {
    /// Send the language to the account: a pick still owed, or this device's own pick the account lacks.
    case push(String)
    /// Take the account's pick as this device's.
    case adopt(String)
    /// Nothing to change: the device already holds the account's pick, or neither has one.
    case keep
}

/// Whether a settlement may hand the account this device's own pick, or only take the account's (after this
/// device's was refused for good, which must not push anything back).
enum LocalPickPolicy: Equatable { case offerToAccount, adoptOnly }

/// `pending`, a pick still owed to the account, is newer than its answer and is pushed; else the account's pick
/// wins whenever it has one that differs from `localLanguage` (this device's own explicit pick, nil when none);
/// with none, this device's own pick becomes the account's unless `policy` is `.adoptOnly`.
func languageSettlement(accountLanguage: String?, localLanguage: String?, policy: LocalPickPolicy, pending: String?) -> LanguageSettlement {
    if let pending { return .push(pending) }
    if let accountLanguage { return accountLanguage == localLanguage ? .keep : .adopt(accountLanguage) }
    if let localLanguage, policy == .offerToAccount { return .push(localLanguage) }
    return .keep
}

/// What a finished language push means.
enum LanguagePushOutcome: Equatable {
    /// The account holds it, and no newer pick is owed: stop owing it.
    case landed
    /// The account holds it, but a pick made while it was on the wire is newer: send that next.
    case superseded
    /// Refused for good, and still the pick owed: stop owing it and take the account's instead.
    case refused
    /// Not confirmed (it failed, or was refused with a newer pick owed): it stays owed for the next try.
    case unconfirmed
}

/// Whether the user picked again while a push was on the wire.
enum PickDuringPush: Equatable { case none, picked }

/// The outcome of pushing `sent` (`failure` nil when it landed), `pending` being the pick owed now and
/// `meanwhile` whether a pick was made while it was on the wire — newer than whatever else reached the
/// account during the push, even when it is the value just sent.
func languagePushOutcome(failure: Error?, sent: String, pending: String?, meanwhile: PickDuringPush) -> LanguagePushOutcome {
    switch failure {
    case nil: return meanwhile == .none && pending == sent ? .landed : .superseded
    case is LanguagePushRefused: return pending == sent ? .refused : .unconfirmed
    default: return .unconfirmed
    }
}

/// What a local pick owes the account.
enum LocalPickRoute: Equatable {
    /// Back on the value the account holds, with no other push on the wire: nothing to send.
    case alreadyHeld
    /// Newer than the account's: owed, and sent after the debounce.
    case owed
}

/// Whether a language push is on the wire.
enum PushWire: Equatable { case idle, busy }

/// A pick back to `accountLanguage` is owed too while a push is on the wire, since that push may already have
/// reached the account.
func localPickRoute(pick: String, accountLanguage: String?, wire: PushWire) -> LocalPickRoute {
    pick == accountLanguage && wire == .idle ? .alreadyHeld : .owed
}
