package services

import org.scalatest.{Failed, Outcome, TestSuite, TestSuiteMixin}
import org.scalatest.exceptions.{GeneratorDrivenPropertyCheckFailedException, TestFailedException}

/**
 * Makes a failing generator-driven property reportable from a forked test JVM.
 *
 * A `forAll` that fails throws a GeneratorDrivenPropertyCheckFailedException holding ScalaCheck's non-serializable
 * `Test.Parameters`. The fork cannot send that event to sbt, ScalaTest's `Framework.tryReact` never resets its retry
 * counter, and the third such failure ends the fork with `System.exit(-1)`: "sbt server disconnected", every later
 * suite unreported. So the failure is rethrown as a plain TestFailedException with the same message and the same
 * stack (hence the same failing line) and no cause.
 */
trait SerializableFailures extends TestSuiteMixin { this: TestSuite =>

  abstract override def withFixture(test: NoArgTest): Outcome =
    super.withFixture(test) match {
      case Failed(property: GeneratorDrivenPropertyCheckFailedException) => Failed(SerializableFailures.plain(property))
      case other                                                         => other
    }
}

object SerializableFailures {
  def plain(property: GeneratorDrivenPropertyCheckFailedException): TestFailedException = {
    val (message, depth) = (property.getMessage, property.failedCodeStackDepth) // read here: the lambdas must capture these two, not `property`
    val plain = new TestFailedException(_ => Some(message), None, _ => depth, None)
    plain.setStackTrace(property.getStackTrace)
    plain
  }
}
