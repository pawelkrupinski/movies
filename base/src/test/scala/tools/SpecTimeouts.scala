package tools

import scala.concurrent.duration.*

/**
 * base's own spec waits: testkit's `tools.SpecTimeouts` (the policy, scaled by `KINOWO_SPEC_TIME_SCALE`) reads the
 * harness configuration, which base cannot see, so a base spec -- the concurrency specs, which must run in base for
 * the mutation run to count them -- takes these two names from here. base's test classpath never holds testkit's, so
 * the same names resolve to exactly one object, and `Eventually` (compiled in from testkit) reads its default from it.
 * A bound on a positive wait costs nothing when green; it only decides how long a broken spec takes to say so.
 */
object SpecTimeouts {
  def Io: FiniteDuration     = 60.seconds
  def Settle: FiniteDuration = 60.seconds
}
