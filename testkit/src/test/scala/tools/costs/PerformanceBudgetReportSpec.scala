package tools.costs

import java.nio.file.Files

import ch.qos.logback.classic.Level
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.LogCapture
import tools.ThePoint.thePoint

class PerformanceBudgetReportSpec extends AnyFlatSpec with Matchers {

  "a budget report that cannot be written" should "say so at WARN rather than lose the figure silently" in {
    // Its parent is a plain file, so the report's directory cannot be made.
    val notADirectory = Files.createTempFile("budget-report-parent", ".txt")
    val report        = PerformanceBudget.Report(notADirectory.resolve("budgets.tsv"))
    val events = try LogCapture.thisThread(classOf[PerformanceBudget.Report].getName)(
      report.record(PerformanceBudget.operations("unwritable-figure", 3), 2))
    finally { val _ = Files.deleteIfExists(notADirectory) }
    thePoint {
      events.filter(_.getLevel == Level.WARN).map(_.getFormattedMessage).exists(_.contains("unwritable-figure")) shouldBe true
    }
  }
}
