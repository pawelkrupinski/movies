package services

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, ObjectInputStream, ObjectOutputStream}

import org.scalatest.{Args, Reporter}
import org.scalatest.events.{Event, TestFailed}
import org.scalatest.exceptions.TestFailedException
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** A forked test JVM must send every failure to sbt, and a failed generator-driven property is the one that cannot be
 *  sent as ScalaTest throws it: a red property would end the fork on the third and hide every later suite. */
class SerializableFailuresSpec extends AnyFlatSpec with Matchers {
  import SerializableFailuresSpec.*

  private def failures: Seq[Throwable] = {
    val events = new java.util.concurrent.ConcurrentLinkedQueue[Event]
    val reporter: Reporter = events.add(_)
    new ThreeFailingProperties().run(None, Args(reporter))
    import scala.jdk.CollectionConverters.*
    events.asScala.toList.collect { case failed: TestFailed => failed.throwable }.flatten
  }

  private def roundTripped(failure: Throwable): Throwable = {
    val bytes = new ByteArrayOutputStream
    new ObjectOutputStream(bytes).writeObject(failure)
    new ObjectInputStream(new ByteArrayInputStream(bytes.toByteArray)).readObject() match {
      case back: Throwable => back
      case other           => fail(s"read back $other")
    }
  }

  "a failing property of an IdentityPropertySpec" should "reach sbt: every one of three failures survives serialization" in {
    failures should have size 3
    failures.foreach(failure => roundTripped(failure).getMessage shouldBe failure.getMessage)
  }

  it should "keep its message and the line it failed on, with no cause" in {
    failures.foreach {
      case failure: TestFailedException =>
        failure.getMessage should include("was not equal")
        failure.failedCodeFileNameAndLineNumberString.getOrElse("") should startWith("SerializableFailuresSpec.scala:")
        Option(failure.getCause) shouldBe None
      case other => fail(s"not a TestFailedException: $other")
    }
  }
}

object SerializableFailuresSpec {
  final class ThreeFailingProperties extends IdentityPropertySpec {
    "a property" should "fail once" in { forAll { (n: Int) => n shouldBe n + 1 } }
    it should "fail twice" in { forAll { (n: Int) => n shouldBe n + 2 } }
    it should "fail three times" in { forAll { (n: Int) => n shouldBe n + 3 } }
  }
}
