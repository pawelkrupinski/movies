package pl.kinowo.auth

// What StateSyncService decides about the account's language pick, apart from the requests and the store
// writes that carry it out: values in, a verdict out. The same decisions, by the same names, as the web's
// `language-sync.js` and iOS's `LanguageSettlement.swift`; `languageSettlement` answers the shared cases of
// `test/resources/language-settlement.json` on all three clients.

/** What a reconcile does with the account's pick against this device's own. */
sealed interface LanguageSettlement {
    /** Send [language] to the account: a pick still owed, or this device's own pick the account lacks. */
    data class Push(val language: String) : LanguageSettlement
    /** Take the account's pick as this device's. */
    data class Adopt(val language: String) : LanguageSettlement
    /** Nothing to change: the device already holds the account's pick, or neither has one. */
    data object Keep : LanguageSettlement
}

/** What a reconcile does with a pick of this device's the account lacks: offer it as the account's, or keep it here
 *  (taking the account's pick after this device's was refused for good, which must not push anything back). */
enum class UnheldPick { Offer, Withhold }

/** [pending], a pick still owed to the account, is newer than its answer and is pushed; else the account's pick
 *  wins whenever it has one that differs from [localLanguage] (this device's own explicit pick, null when none);
 *  with none, [unheld] says whether this device's own pick becomes the account's. */
fun languageSettlement(accountLanguage: String?, localLanguage: String?, unheld: UnheldPick, pending: String?): LanguageSettlement =
    when {
        pending != null -> LanguageSettlement.Push(pending)
        accountLanguage != null && accountLanguage != localLanguage -> LanguageSettlement.Adopt(accountLanguage)
        accountLanguage == null && localLanguage != null && unheld == UnheldPick.Offer -> LanguageSettlement.Push(localLanguage)
        else -> LanguageSettlement.Keep
    }

/** What a finished language push means. */
enum class LanguagePushOutcome {
    /** The account holds it, and no newer pick is owed: stop owing it. */
    Landed,
    /** The account holds it, but a pick made while it was on the wire is newer: send that next. */
    Superseded,
    /** Refused for good, and still the pick owed: stop owing it and take the account's instead. */
    Refused,
    /** Not confirmed (it failed, or was refused with a newer pick owed): it stays owed for the next try. */
    Unconfirmed,
}

/** Whether a pick was made while a push was on the wire. */
enum class NewerPick { None, MadeMeanwhile }

/** The outcome of pushing [sent] ([failure] null when it landed), [pending] being the pick owed now and
 *  [newer] whether a pick was made while it was on the wire — newer than whatever else reached the
 *  account during the push, even when it is the value just sent. */
fun languagePushOutcome(failure: Throwable?, sent: String, pending: String?, newer: NewerPick): LanguagePushOutcome =
    when {
        failure == null && newer == NewerPick.None && pending == sent -> LanguagePushOutcome.Landed
        failure == null -> LanguagePushOutcome.Superseded
        failure is LanguagePushRefused && pending == sent -> LanguagePushOutcome.Refused
        else -> LanguagePushOutcome.Unconfirmed
    }

/** What a local pick owes the account. */
enum class LocalPickRoute {
    /** Back on the value the account holds, with no other push on the wire: nothing to send. */
    AlreadyHeld,
    /** Newer than the account's: owed, and sent after the debounce. */
    Owed,
}

/** Whether a language push is on the wire. */
enum class PushWire { Idle, Busy }

/** A pick back to [accountLanguage] is owed too while a push is on the wire, since that push may already have
 *  reached the account. */
fun localPickRoute(pick: String, accountLanguage: String?, wire: PushWire): LocalPickRoute =
    if (pick == accountLanguage && wire == PushWire.Idle) LocalPickRoute.AlreadyHeld else LocalPickRoute.Owed
