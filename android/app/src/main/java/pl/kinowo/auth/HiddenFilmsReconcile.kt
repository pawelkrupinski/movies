package pl.kinowo.auth

import pl.kinowo.data.HiddenFilmsOp

// What StateSyncService decides about one country's hidden films, apart from the requests and the store
// writes that carry it out: values in, the writes owed out. Mirrors iOS `HiddenFilmsReconcile.swift`.

/** The validators a conditional fetch sends back; both null when none are kept. */
data class HiddenFilmsValidators(val etag: String?, val lastModified: String?) {
    companion object {
        /** None kept: the next fetch is unconditional. */
        val None = HiddenFilmsValidators(null, null)
    }
}

val HiddenFilmsState.validators: HiddenFilmsValidators get() = HiddenFilmsValidators(etag, lastModified)

/** The writes a reconcile owes the local store, each null when that part is left as it is. */
data class HiddenFilmsWrites(
    val films: Set<String>? = null,
    val queue: List<HiddenFilmsOp>? = null,
    val validators: HiddenFilmsValidators? = null,
)

/** An already migrated country: a changed answer REPLACES the local set (the server is authoritative, so a
 *  hide removed elsewhere stays removed) and its validators are kept; "not modified" leaves everything. */
fun refreshPlan(answer: HiddenFilmsFetchResult, local: Set<String>): HiddenFilmsWrites = when (answer) {
    HiddenFilmsFetchResult.NotModified -> HiddenFilmsWrites()
    is HiddenFilmsFetchResult.Changed ->
        HiddenFilmsWrites(films = answer.state.hiddenFilms.takeIf { it != local }, validators = answer.state.validators)
}

/** A country's first reconcile: the answer (null when there was none) unioned with the local set, and each
 *  LOCAL-ONLY title queued after [queued] as a hide, like any edit, so an unhide made meanwhile is sent after it.
 *  With nothing owed the merged set IS the server's, and its validators are kept; otherwise the queue's flush
 *  settles them. */
fun unionPlan(local: Set<String>, remote: HiddenFilmsState?, queued: List<HiddenFilmsOp>): HiddenFilmsWrites {
    val remoteFilms = remote?.hiddenFilms.orEmpty()
    val merged = (local + remoteFilms).takeIf { it != local }
    val owed = local - remoteFilms
    return if (owed.isEmpty()) HiddenFilmsWrites(films = merged, validators = remote?.validators)
    else HiddenFilmsWrites(films = merged, queue = queued + owed.map(HiddenFilmsOp::Hide))
}

/** The validators once a write left the queue: its answer's when it was the last one owed and its set is
 *  exactly the local one; else none (another device changed the set, more edits are queued, or it was refused
 *  for good, [answer] null), since they would vouch for a set this device doesn't hold. */
fun validatorsAfterWrite(answer: HiddenFilmsState?, remaining: List<HiddenFilmsOp>, local: Set<String>): HiddenFilmsValidators =
    if (answer != null && remaining.isEmpty() && answer.hiddenFilms == local) answer.validators else HiddenFilmsValidators.None

/** Whether a queued write left the queue: accepted, or refused for good ([HiddenFilmsWriteRefused]: resent,
 *  it would only be refused again and hold back every edit behind it). Any other failure keeps it queued. */
fun leftTheQueue(failure: Throwable?): Boolean = failure == null || failure is HiddenFilmsWriteRefused
