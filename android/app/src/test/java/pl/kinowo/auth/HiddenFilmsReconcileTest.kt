package pl.kinowo.auth

import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Test
import pl.kinowo.data.HiddenFilmsOp
import java.io.IOException

/** The hidden-films decisions StateSyncService dispatches on, as plain values. */
class HiddenFilmsReconcileTest {
    private val answer = HiddenFilmsState(setOf("A", "B"), "e1", "m1")

    @Test
    fun aRefreshReplacesAChangedSetKeepsItsValidatorsAndLeavesNotModifiedAlone() {
        assertEquals(HiddenFilmsWrites(), refreshPlan(HiddenFilmsFetchResult.NotModified, setOf("A")))
        assertEquals(HiddenFilmsWrites(films = setOf("A", "B"), validators = HiddenFilmsValidators("e1", "m1")),
            refreshPlan(HiddenFilmsFetchResult.Changed(answer), setOf("A")))
        assertEquals(HiddenFilmsWrites(validators = HiddenFilmsValidators("e1", "m1")),
            refreshPlan(HiddenFilmsFetchResult.Changed(answer), setOf("A", "B")))
    }

    @Test
    fun aFirstUnionQueuesEachLocalOnlyTitleAfterTheQueueAndKeepsTheValidatorsOnlyWithNothingOwed() {
        val queued = listOf<HiddenFilmsOp>(HiddenFilmsOp.Unhide("Z"))
        assertEquals(HiddenFilmsWrites(films = setOf("A", "B", "C"), queue = queued + HiddenFilmsOp.Hide("C")),
            unionPlan(setOf("A", "C"), answer, queued))
        assertEquals(HiddenFilmsWrites(films = setOf("A", "B"), validators = HiddenFilmsValidators("e1", "m1")),
            unionPlan(setOf("A"), answer, emptyList()))
        assertEquals(HiddenFilmsWrites(queue = listOf(HiddenFilmsOp.Hide("A"))), unionPlan(setOf("A"), null, emptyList()))
        assertEquals(HiddenFilmsWrites(), unionPlan(emptySet(), null, emptyList()))
    }

    @Test
    fun aWritesValidatorsAreKeptOnlyForTheLastOneOwedMatchingTheLocalSet() {
        val kept = HiddenFilmsValidators("e1", "m1")
        assertEquals(kept, validatorsAfterWrite(answer, emptyList(), setOf("A", "B")))
        assertEquals(HiddenFilmsValidators.None, validatorsAfterWrite(answer, listOf(HiddenFilmsOp.Clear), setOf("A", "B")))
        assertEquals(HiddenFilmsValidators.None, validatorsAfterWrite(answer, emptyList(), setOf("A")))
        assertEquals(HiddenFilmsValidators.None, validatorsAfterWrite(null, emptyList(), setOf("A", "B")))
    }

    @Test
    fun aWriteLeavesTheQueueWhenAcceptedOrRefusedForGood() {
        assertTrue(leftTheQueue(null))
        assertTrue(leftTheQueue(HiddenFilmsWriteRefused(400)))
        assertFalse(leftTheQueue(IOException("offline")))
    }
}
