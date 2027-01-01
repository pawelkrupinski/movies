package services.tasks

import models.TaskType
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable

/** One worker takes a single observer; `composite` lets every sink see every task, in the order given. */
class TaskObserverSpec extends AnyFlatSpec with Matchers {

  private val task = Task("t", TaskType.ScrapeChunk, "d", Map.empty, 1)

  private def recording(name: String, events: mutable.ListBuffer[String]) = new TaskObserver {
    def onStarted(task: Task): Unit                                       = events += s"$name started ${task.id}"
    def onFinished(task: Task, outcome: String, handleMillis: Long): Unit = events += s"$name finished ${task.id} $outcome ${handleMillis}ms"
  }

  "a composite observer" should "tell every observer of a claim and of an outcome, in order" in {
    val events = mutable.ListBuffer.empty[String]
    val both   = TaskObserver.composite(recording("first", events), recording("second", events))
    both.onStarted(task)
    both.onFinished(task, "done", 12L)
    events.toList shouldBe List("first started t", "second started t", "first finished t done 12ms", "second finished t done 12ms")
  }
}
