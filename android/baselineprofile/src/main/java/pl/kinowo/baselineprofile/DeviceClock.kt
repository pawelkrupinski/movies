package pl.kinowo.baselineprofile

import java.time.Clock

/** The benchmark process's one read of the platform's clock (an `adapter` row of `test/resources/design-rules.tsv`):
 *  the tests are its composition roots and hand it to [FixtureBackend]. */
internal fun deviceClock(): Clock = Clock.systemUTC()
