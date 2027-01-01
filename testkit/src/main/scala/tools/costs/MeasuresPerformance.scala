package tools.costs

import org.scalatest.Tag

/**
 * Tags a test case whose verdict is a measurement of the running JVM: heap a block allocated ([[AllocationMeter]],
 * `tools.ThreadAllocation`), CPU it took ([[CpuMeter]]) or heap it retained ([[HeapMeter]]).
 *
 * Such a bound is meaningless under mutation instrumentation: stryker4s's mutation switching and coverage probes allocate
 * inside the code under test (Code reports 52976613528: `ListingKeySpec`'s "building nothing per comparison" read 694144
 * bytes against a bound of 630275 in stryker's initial test run, which passes in every normal run, and a failed initial run
 * aborts the whole module's job). The mutation run excludes this tag (`-l`, scripts/code_reports.py); every other run
 * keeps the test. Such a test kills no mutant meaningfully, so a case that also asserts behaviour splits: the behaviour
 * stays untagged, the measurement carries this tag. `MeasuresPerformanceTaggedSpec` fails a measuring case without it.
 */
object MeasuresPerformance extends Tag("tools.costs.MeasuresPerformance")
